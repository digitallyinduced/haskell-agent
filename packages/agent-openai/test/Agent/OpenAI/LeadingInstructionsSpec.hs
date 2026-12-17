module Agent.OpenAI.LeadingInstructionsSpec (spec) where

import Agent.OpenAI.Request
    ( instructionsTrailInput
    , leadingInstructionsMessage
    , withLeadingInstructions
    )
import Agent.Responses.Types
import qualified Agent.Responses.Types as Responses (ResponseCreateParams(..))
import Data.Text (Text)
import Test.Hspec

spec :: Spec
spec = describe "Agent.OpenAI.Request leading instructions" do
    describe "instructionsTrailInput" do
        it "covers the models from GPT-6.2 on" do
            map instructionsTrailInput ["gpt-6.2-sol", "gpt-6.2-astra", "gpt-6.3-astra", "gpt-7-sol", "gpt-6.10-sol"]
                `shouldBe` [True, True, True, True, True]

        it "leaves earlier models and other providers alone" do
            map instructionsTrailInput ["gpt-6.1-sol", "gpt-6.1-terra", "gpt-6-luna", "gpt-6-astra", "gpt-5.6-sol", "grok-4", "gpt-x.y"]
                `shouldBe` [False, False, False, False, False, False, False]

    describe "withLeadingInstructions" do
        it "moves the instructions into a leading developer message" do
            let prepared = withLeadingInstructions (request "gpt-6.2-sol" [userTurn "Hallo"])
            prepared.instructions `shouldBe` Nothing
            prepared.input `shouldBe` Just (ResponseInputItems [leading, userTurn "Hallo"])

        it "turns a text input into a user message after them" do
            let prepared = withLeadingInstructions (request "gpt-6.2-sol" [])
                    { Responses.input = Just (ResponseInputText "Hallo") }
            prepared.input `shouldBe` Just (ResponseInputItems [leading, userTurn "Hallo"])

        it "keeps the field for earlier models, blank instructions and a continuation" do
            let older = request "gpt-6.1-sol" [userTurn "Hallo"]
                blank = (request "gpt-6.2-sol" [userTurn "Hallo"]) { Responses.instructions = Just "  " }
                continuation = (request "gpt-6.2-sol" [userTurn "Hallo"])
                    { Responses.previousResponseId = Just "resp_1" }
            withLeadingInstructions older `shouldBe` older
            withLeadingInstructions blank `shouldBe` blank
            withLeadingInstructions continuation `shouldBe` continuation

request :: Text -> [ResponseItem] -> ResponseCreateParams
request modelName items = defaultResponseCreateParams
    { Responses.model = Just modelName
    , Responses.instructions = Just "You are the assistant."
    , Responses.input = Just (ResponseInputItems items)
    }

userTurn :: Text -> ResponseItem
userTurn value = MessageItem ResponseMessage
    { messageId = Nothing, role = RoleUser
    , content = MessageContentParts [InputTextPart value Nothing]
    , status = Nothing, phase = Nothing, passthrough = Nothing
    }

leading :: ResponseItem
leading = leadingInstructionsMessage "You are the assistant."
