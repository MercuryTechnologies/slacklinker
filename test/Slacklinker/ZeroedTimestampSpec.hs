module Slacklinker.ZeroedTimestampSpec (spec) where

import Slacklinker.SplitUrl (SlackUrlParts, splitSlackUrl)
import Slacklinker.ZeroedTimestamp (HistoryContinuation (..), SecondMatch (..), SecondWindow (..), ZeroedLink (..), ZeroedTimestamp, classifyLink, historyContinuation, matchSecond, parseZeroedTimestamp, secondWindow)
import Test.HUnit (assertFailure)
import TestImport
import Web.Slack.Common (Cursor (..))
import Web.Slack.Conversation (ResponseMetadata (..))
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
      parts <- urlFixture "https://mercury.enterprise.slack.com/archives/C02G00C8U3U/p1797430746000000"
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

  describe "matchSecond" do
    it "resolves to the only message in the second" do
      matchSecond LastPage ["1797430746.181169"] `shouldBe` MatchedOne "1797430746.181169"

    it "drops the link when the second has no messages" do
      matchSecond LastPage [] `shouldBe` MatchedNone

    it "drops the link when the second has several messages" do
      matchSecond LastPage ["1797430746.181169", "1797430746.532001"] `shouldBe` MatchedSeveral

    it "drops the link when Slack has another page for the second" do
      matchSecond MorePages ["1797430746.181169"] `shouldBe` MatchedSeveral

  describe "historyContinuation" do
    it "reads an empty next cursor as the last page" do
      historyContinuation (Just ResponseMetadata {responseMetadataNextCursor = Just (Cursor "")}) `shouldBe` LastPage

    it "reads a non-empty next cursor as more pages" do
      historyContinuation (Just ResponseMetadata {responseMetadataNextCursor = Just (Cursor "bmV4dF90czoxNzk3")}) `shouldBe` MorePages
