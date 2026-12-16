module Slacklinker.ZeroedTimestampSpec (spec) where

import Data.Aeson.KeyMap qualified as KeyMap (empty)
import Slacklinker.SplitUrl (SlackUrlParts, splitSlackUrl)
import Slacklinker.ZeroedTimestamp (DropReason (..), Resolution (..), SecondWindow (..), ZeroedLink (..), ZeroedTimestamp, classifyLink, parseZeroedTimestamp, resolveFromHistory, secondWindow)
import Test.HUnit (assertFailure)
import TestImport
import Web.Slack.Common (Cursor (..), Message (..), MessageType (..), ResponseSlackError (..), SlackClientError (..), SlackMessageText (..), timestampFromText)
import Web.Slack.Conversation (HistoryRsp (..), ResponseMetadata (..))
import Web.Slack.Types (SlackTimestamp (..))

zeroedFixture :: Text -> IO ZeroedTimestamp
zeroedFixture timestamp =
  case parseZeroedTimestamp timestamp of
    Just zeroed -> pure zeroed
    Nothing -> assertFailure $ "fixture is not a zeroed timestamp: " <> unpack timestamp

urlFixture :: Text -> IO SlackUrlParts
urlFixture url =
  case splitSlackUrl url of
    Just parts -> pure parts
    Nothing -> assertFailure $ "fixture is not a Slack message URL: " <> unpack url

zeroedLinkFixture :: Text -> IO (ZeroedLink, SlackUrlParts)
zeroedLinkFixture url = do
  parts <- urlFixture url
  case classifyLink parts of
    Just zeroedLink -> pure (zeroedLink, parts)
    Nothing -> assertFailure $ "fixture has no zeroed timestamp: " <> unpack url

messageFixture :: Text -> IO Message
messageFixture timestamp =
  case timestampFromText timestamp of
    Right slackTimestamp ->
      pure
        Message
          { messageType = MessageTypeMessage
          , messageUser = Nothing
          , messageText = SlackMessageText ""
          , messageTs = slackTimestamp
          }
    Left problem -> assertFailure $ "fixture is not a Slack timestamp: " <> problem

-- | A history response with the given message timestamps and @next_cursor@.
historyFixture :: [Text] -> Text -> IO HistoryRsp
historyFixture timestamps nextCursor = do
  messages <- traverse messageFixture timestamps
  pure
    HistoryRsp
      { historyRspMessages = messages
      , historyRspResponseMetadata = Just ResponseMetadata {responseMetadataNextCursor = Just (Cursor nextCursor)}
      }

topLevelZeroedUrl :: Text
topLevelZeroedUrl = "https://mercury.enterprise.slack.com/archives/C02G00C8U3U/p1797430746000000"

spec :: Spec
spec = do
  describe "parseZeroedTimestamp" do
    it "recognises a timestamp whose fraction is zeroed" do
      isJust (parseZeroedTimestamp "1797430746.000000") `shouldBe` True

    it "ignores a timestamp with a real fraction" do
      parseZeroedTimestamp "1797430746.181169" `shouldBe` Nothing

    it "ignores a fraction that only ends in zeros" do
      parseZeroedTimestamp "1797430746.100000" `shouldBe` Nothing

    it "ignores text with no whole seconds" do
      parseZeroedTimestamp ".000000" `shouldBe` Nothing

  describe "secondWindow" do
    it "covers the whole second the zeroed timestamp names" do
      zeroed <- zeroedFixture "1797430746.000000"
      let SecondWindow {oldest = SlackTimestamp {slackTimestampTs = oldestTs}, latest = SlackTimestamp {slackTimestampTs = latestTs}} = secondWindow zeroed
      (oldestTs, latestTs) `shouldBe` ("1797430746.000000", "1797430746.999999")

  describe "classifyLink" do
    it "finds a zeroed timestamp on a link to a message outside any thread" do
      parts <- urlFixture topLevelZeroedUrl
      zeroed <- zeroedFixture "1797430746.000000"
      classifyLink parts `shouldBe` Just (ZeroedMessageTimestamp zeroed)

    it "finds a zeroed thread timestamp on a link to a reply" do
      parts <- urlFixture "https://jadeapptesting.slack.com/archives/C045V0VJT16/p1668735634647249?thread_ts=1665014817.000000&cid=C045V0VJT16"
      zeroed <- zeroedFixture "1665014817.000000"
      classifyLink parts `shouldBe` Just (ZeroedThreadTimestamp zeroed)

    it "ignores a zeroed message timestamp when the thread timestamp is real" do
      parts <- urlFixture "https://jadeapptesting.slack.com/archives/C045V0VJT16/p1668735634000000?thread_ts=1665014817.153719&cid=C045V0VJT16"
      classifyLink parts `shouldBe` Nothing

    it "ignores a link with real timestamps" do
      parts <- urlFixture "https://mercury.enterprise.slack.com/archives/C02G00C8U3U/p1797430746181169"
      classifyLink parts `shouldBe` Nothing

  describe "resolveFromHistory" do
    it "rewrites a message link to the only message in the second" do
      (zeroedLink, parts) <- zeroedLinkFixture topLevelZeroedUrl
      history <- historyFixture ["1797430746.181169"] ""
      expected <- urlFixture "https://mercury.enterprise.slack.com/archives/C02G00C8U3U/p1797430746181169"
      resolveFromHistory zeroedLink parts (Right history) `shouldBe` Resolved expected

    it "rewrites the thread timestamp of a reply link to the only message in the second" do
      (zeroedLink, parts) <- zeroedLinkFixture "https://jadeapptesting.slack.com/archives/C045V0VJT16/p1668735634647249?thread_ts=1665014817.000000&cid=C045V0VJT16"
      history <- historyFixture ["1665014817.153719"] ""
      expected <- urlFixture "https://jadeapptesting.slack.com/archives/C045V0VJT16/p1668735634647249?thread_ts=1665014817.153719&cid=C045V0VJT16"
      resolveFromHistory zeroedLink parts (Right history) `shouldBe` Resolved expected

    it "drops the link when the second has no messages" do
      (zeroedLink, parts) <- zeroedLinkFixture topLevelZeroedUrl
      history <- historyFixture [] ""
      resolveFromHistory zeroedLink parts (Right history) `shouldBe` Dropped NoMessageInSecond

    it "drops the link when the second has several messages" do
      (zeroedLink, parts) <- zeroedLinkFixture topLevelZeroedUrl
      history <- historyFixture ["1797430746.532001", "1797430746.181169"] ""
      resolveFromHistory zeroedLink parts (Right history) `shouldBe` Dropped SeveralMessagesInSecond

    it "drops the link when Slack has another page for the second" do
      (zeroedLink, parts) <- zeroedLinkFixture topLevelZeroedUrl
      history <- historyFixture ["1797430746.181169"] "bmV4dF90czoxNzk3"
      resolveFromHistory zeroedLink parts (Right history) `shouldBe` Dropped SeveralMessagesInSecond

    it "drops the link when Slack cannot be asked" do
      (zeroedLink, parts) <- zeroedLinkFixture topLevelZeroedUrl
      let slackError = SlackError ResponseSlackError {errorText = "not_in_channel", responseMetadata = KeyMap.empty}
      resolveFromHistory zeroedLink parts (Left slackError) `shouldBe` Dropped (HistoryUnavailable slackError)
