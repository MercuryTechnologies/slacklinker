{- | Links whose Slack timestamp has a zeroed fraction.

A Slack message timestamp (@ts@) such as @1797430746.181169@ is the message's
ID: whole seconds, then six digits that make it unique. Links written by hand,
notably by LLMs, sometimes keep the seconds and zero the fraction, giving
@p1797430746000000@. The Slack client opens such a link at the right point in
the channel, so it looks correct, but @chat.postMessage@ with that @thread_ts@
finds no message and posts at the top level of the channel instead of in a
thread.

When the timestamp that decides which thread Slacklinker replies to has a
zeroed fraction, we ask Slack for the channel's messages within that second.
If there is exactly one, we use its timestamp. Otherwise we drop the link
rather than risk a top-level post.
-}
module Slacklinker.ZeroedTimestamp (
  ZeroedTimestamp,
  parseZeroedTimestamp,
  SecondWindow (..),
  secondWindow,
  ZeroedLink (..),
  classifyLink,
  DropReason (..),
  Resolution (..),
  resolveFromHistory,
  resolveZeroedLink,
) where

import Data.Char (isDigit)
import Data.Text qualified as Text (all, splitOn)
import Data.Time.Clock (NominalDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Slacklinker.App (HasApp)
import Slacklinker.Import
import Slacklinker.Sender.Internal (runSlackEither)
import Slacklinker.Sender.Types (WorkspaceMeta (..))
import Slacklinker.SplitUrl (SlackUrlParts (..), buildSlackUrl)
import Web.Slack (conversationsHistory)
import Web.Slack.Common (Cursor (..), Message (..), SlackClientError)
import Web.Slack.Conversation (HistoryReq (..), HistoryRsp (..), ResponseMetadata (..), mkHistoryReq)
import Web.Slack.Types (SlackTimestamp (..))

-- | A Slack timestamp whose fraction is @000000@, holding its whole seconds.
newtype ZeroedTimestamp = ZeroedTimestamp Integer
  deriving stock (Eq, Show)

-- | Recognise a timestamp in Slack's API format whose fraction is @000000@.
parseZeroedTimestamp :: Text -> Maybe ZeroedTimestamp
parseZeroedTimestamp timestamp =
  case Text.splitOn "." timestamp of
    [wholeSeconds, "000000"] | Text.all isDigit wholeSeconds -> ZeroedTimestamp <$> readMay wholeSeconds
    _ -> Nothing

-- | The inclusive range of timestamps within one second.
data SecondWindow = SecondWindow
  { oldest :: SlackTimestamp
  , latest :: SlackTimestamp
  }
  deriving stock (Eq, Show)

-- | The second a zeroed timestamp names, from @.000000@ to @.999999@.
secondWindow :: ZeroedTimestamp -> SecondWindow
secondWindow (ZeroedTimestamp wholeSeconds) =
  let timestampAt :: Text -> NominalDiffTime -> SlackTimestamp
      timestampAt fraction offset =
        SlackTimestamp
          { slackTimestampTs = tshow wholeSeconds <> "." <> fraction
          , slackTimestampTime = posixSecondsToUTCTime (fromInteger wholeSeconds + offset)
          }
   in SecondWindow
        { oldest = timestampAt "000000" 0
        , latest = timestampAt "999999" 0.999999
        }

-- | Which timestamp of a link is zeroed, when it is the one that decides the thread we reply to.
data ZeroedLink
  = -- | The link names a reply with @?thread_ts=@, and that thread timestamp is zeroed.
    ZeroedThreadTimestamp ZeroedTimestamp
  | -- | The link names a message outside any thread, and its timestamp is zeroed.
    ZeroedMessageTimestamp ZeroedTimestamp
  deriving stock (Eq, Show)

{- | Find a zeroed timestamp that decides which thread a link replies to.

A link with a real @thread_ts@ replies to that thread whatever its message
timestamp is, so only its thread timestamp matters.
-}
classifyLink :: SlackUrlParts -> Maybe ZeroedLink
classifyLink parts =
  case parts.threadTs of
    Just threadTimestamp -> ZeroedThreadTimestamp <$> parseZeroedTimestamp threadTimestamp
    Nothing -> ZeroedMessageTimestamp <$> parseZeroedTimestamp parts.messageTs

zeroedLinkTimestamp :: ZeroedLink -> ZeroedTimestamp
zeroedLinkTimestamp zeroedLink =
  case zeroedLink of
    ZeroedThreadTimestamp zeroed -> zeroed
    ZeroedMessageTimestamp zeroed -> zeroed

withResolvedTimestamp :: ZeroedLink -> Text -> SlackUrlParts -> SlackUrlParts
withResolvedTimestamp zeroedLink resolvedTimestamp parts =
  case zeroedLink of
    ZeroedThreadTimestamp _ -> parts {threadTs = Just resolvedTimestamp}
    ZeroedMessageTimestamp _ -> parts {messageTs = resolvedTimestamp}

-- | Whether Slack has more messages in the requested window than the page it returned.
data HistoryContinuation
  = LastPage
  | MorePages

-- | Slack signals another page with a non-empty @next_cursor@.
historyContinuation :: Maybe ResponseMetadata -> HistoryContinuation
historyContinuation metadata =
  case metadata of
    Just ResponseMetadata {responseMetadataNextCursor = Just (Cursor nextCursor)} | not (null nextCursor) -> MorePages
    _ -> LastPage

messageTimestamp :: Message -> Text
messageTimestamp Message {messageTs = SlackTimestamp {slackTimestampTs}} = slackTimestampTs

-- | Why a link with a zeroed timestamp was dropped.
data DropReason
  = HistoryUnavailable SlackClientError
  | NoMessageInSecond
  | SeveralMessagesInSecond
  deriving stock (Eq, Show)

-- | What a link with a zeroed timestamp resolves to.
data Resolution
  = Resolved SlackUrlParts
  | Dropped DropReason
  deriving stock (Eq, Show)

{- | Decide what a link with a zeroed timestamp resolves to, given Slack's
history for the second it names. A single message only counts as a match when
Slack has no further page.
-}
resolveFromHistory :: ZeroedLink -> SlackUrlParts -> Either SlackClientError HistoryRsp -> Resolution
resolveFromHistory zeroedLink parts historyResponse =
  case historyResponse of
    Left slackError -> Dropped (HistoryUnavailable slackError)
    Right HistoryRsp {historyRspMessages, historyRspResponseMetadata} ->
      case (historyContinuation historyRspResponseMetadata, historyRspMessages) of
        (MorePages, _) -> Dropped SeveralMessagesInSecond
        (LastPage, [onlyMessage]) -> Resolved (withResolvedTimestamp zeroedLink (messageTimestamp onlyMessage) parts)
        (LastPage, []) -> Dropped NoMessageInSecond
        (LastPage, _) -> Dropped SeveralMessagesInSecond

describeDropReason :: DropReason -> Text
describeDropReason reason =
  case reason of
    HistoryUnavailable slackError -> "could not read channel history: " <> pack (displayException slackError)
    NoMessageInSecond -> "no message in that second"
    SeveralMessagesInSecond -> "several messages in that second"

{- | Resolve a link whose thread-deciding timestamp is zeroed to the one message
Slack has in that second, or drop it. Other links are returned unchanged
without calling Slack.
-}
resolveZeroedLink :: (HasApp m, MonadIO m) => WorkspaceMeta -> SlackUrlParts -> m (Maybe SlackUrlParts)
resolveZeroedLink workspaceMeta parts =
  case classifyLink parts of
    Nothing -> pure (Just parts)
    Just zeroedLink -> do
      let searchWindow = secondWindow (zeroedLinkTimestamp zeroedLink)
          historyRequest =
            (mkHistoryReq parts.channelId)
              { historyReqOldest = Just searchWindow.oldest
              , historyReqLatest = Just searchWindow.latest
              , historyReqInclusive = True
              }
      historyResponse <- runSlackEither workspaceMeta.token \slackConfig -> conversationsHistory slackConfig historyRequest
      case resolveFromHistory zeroedLink parts historyResponse of
        Resolved resolvedParts -> pure (Just resolvedParts)
        Dropped reason -> do
          let linkDescription = fromMaybe (tshow parts) (buildSlackUrl parts)
          logInfo $ "Dropping link with zeroed timestamp " <> linkDescription <> ": " <> describeDropReason reason
          pure Nothing
