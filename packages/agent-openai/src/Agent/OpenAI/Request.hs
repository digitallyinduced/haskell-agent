-- | Request normalization for the ChatGPT Codex transport.
module Agent.OpenAI.Request
    ( sanitizeCodexRequest
    , instructionsTrailInput
    , withLeadingInstructions
    , leadingInstructionsMessage
    ) where

import Agent.OpenAI.ModelMetadata (isCodexResponsesLiteModel)
import Agent.Responses.Request
    ( filterRequestCompactionCheckpointsByOrigin
    , stripLocalCompactionMarker
    , stripReplayedInputStatus
    )
import Agent.Responses.Types
import qualified Agent.Responses.Types as Responses (ResponseCreateParams(..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead

-- | Keep Codex-incompatible fields out of the serialized request.
--
-- Retention is provider-managed for this transport. Sending a retained value
-- explicitly is model-dependent and can make an otherwise valid request fail
-- after the provider routes a response chain to a different model.
--
-- @content_item_kinds@ is a local prefix marker used to keep Responses Lite
-- instructions attached across request rebuilds. Codex only sends it when a
-- client feature flag is on; the current Responses Lite endpoint rejects it as
-- an unknown parameter, so strip it at the wire boundary and leave the
-- in-memory request params unchanged.
--
-- Responses Lite also requires @parallel_tool_calls=false@. Compaction and
-- other request rebuilds can flip that flag back to true, so restore the
-- Lite contract here for both HTTP and WebSocket.
--
-- Responses Lite rejects every request whose @reasoning.context@ is not
-- @all_turns@. Callers that assemble 'ResponseCreateParams' directly, rather
-- than through the runtime's provider request builder, leave the context
-- unset, so set it here for both transports too.
--
-- The Codex backend never stores responses and rejects a request whose
-- @store@ is not @false@. The WebSocket envelope already forces it; set it in
-- the shared request so the HTTP body carries it as well.
--
-- Codex only accepts message ids it issued itself (@msg…@). A caller may keep
-- a local identifier for a persisted input message in the same slot; replaying
-- it fails the whole request with @invalid_id_prefix@, so drop such ids.
--
-- Replayed transcript items must not carry their provider lifecycle @status@
-- either: Codex never sends it, and Responses Lite rejects it as an unknown
-- parameter on reasoning items. 'withRequestInput' already drops it for every
-- backend; repeating that here keeps the Codex wire contract independent of
-- how a caller assembled the request.
sanitizeCodexRequest :: ResponseCreateParams -> ResponseCreateParams
sanitizeCodexRequest ResponseCreateParams
        { promptCacheRetention = _
        , input
        , parallelToolCalls
        , reasoning
        , ..
        } =
    stripLocalCompactionMarker $
        filterRequestCompactionCheckpointsByOrigin
            keepOpenAiOrLegacyCheckpoint $
            ResponseCreateParams
                { promptCacheRetention = Nothing
                , input =
                    fmap
                        (stripReplayedInputStatus . stripContentItemKindsInput)
                        input
                , parallelToolCalls =
                    if responsesLite
                        then Just False
                        else parallelToolCalls
                , reasoning =
                    if responsesLite
                        then Just (withAllTurnsContext reasoning)
                        else reasoning
                , store = Just False
                , ..
                }
  where
    responsesLite = maybe False isCodexResponsesLiteModel model
    keepOpenAiOrLegacyCheckpoint = \case
        Nothing -> True
        Just origin -> origin == "openai"

withAllTurnsContext :: Maybe ReasoningConfig -> ReasoningConfig
withAllTurnsContext = \case
    Just ReasoningConfig{effort, generateSummary, reasoningMode, summary} ->
        ReasoningConfig
            { context = Just "all_turns"
            , effort
            , generateSummary
            , reasoningMode
            , summary
            }
    Nothing ->
        ReasoningConfig
            { context = Just "all_turns"
            , effort = Nothing
            , generateSummary = Nothing
            , reasoningMode = Nothing
            , summary = Nothing
            }

stripContentItemKindsInput :: ResponseInput -> ResponseInput
stripContentItemKindsInput = \case
    ResponseInputItems items ->
        ResponseInputItems (map stripContentItemKindsItem items)
    other -> other

stripContentItemKindsItem :: ResponseItem -> ResponseItem
stripContentItemKindsItem = \case
    MessageItem (ResponseMessage itemId content role status phase passthrough) ->
        MessageItem
            (ResponseMessage
                (providerMessageId itemId)
                content
                role
                status
                phase
                (stripItemPassthrough passthrough))
    AgentMessageItem message ->
        AgentMessageItem message
            { passthrough = stripItemPassthrough message.passthrough }
    other -> other

providerMessageId :: Maybe Text -> Maybe Text
providerMessageId = \case
    Just itemId | "msg" `Text.isPrefixOf` itemId -> Just itemId
    _ -> Nothing

stripItemPassthrough
    :: Maybe InternalChatMetadata
    -> Maybe InternalChatMetadata
stripItemPassthrough = \case
    Nothing -> Nothing
    Just metadata ->
        let cleaned = metadata { contentItemKinds = Nothing }
        in if cleaned == InternalChatMetadata
                { turnId = Nothing
                , createTime = Nothing
                , contentItemKinds = Nothing
                , executedToolCalls = Nothing
                }
            then Nothing
            else Just cleaned

-- | Models starting with GPT-6.2 append the top-level @instructions@ after
-- @input@, past every prompt-cache breakpoint, bill them as uncached input on
-- every request, and do not carry them over with @previous_response_id@
-- (OpenAI prompt caching guide). An application whose 36k-token instructions
-- went in that field paid them fresh on every request after switching to
-- gpt-6.2-sol, while its tools and history were read from the cache.
instructionsTrailInput :: Text -> Bool
instructionsTrailInput model = case Text.stripPrefix "gpt-" model of
    Just rest -> case Text.splitOn "." (Text.takeWhile (/= '-') rest) of
        [major, minor] -> atLeast62 (number major) (number minor)
        [major] -> atLeast62 (number major) (Just 0)
        _ -> False
    Nothing -> False
  where
    number :: Text -> Maybe Int
    number value = case TextRead.decimal value of
        Right (parsed, "") -> Just parsed
        _ -> Nothing
    atLeast62 :: Maybe Int -> Maybe Int -> Bool
    atLeast62 (Just major) (Just minor) = major > 6 || (major == 6 && minor >= 2)
    atLeast62 _ _ = False

-- | A complete request for such a model carries its instructions as the first
-- item of its input, a developer message, as Codex sends its base
-- instructions: the end of that message is a cache breakpoint, so every later
-- request of the conversation reads it from the cache. A continuation
-- (@previous_response_id@) is left unchanged: the server history it continues
-- decides whether the instructions are already there ('Agent.OpenAI.Turn').
withLeadingInstructions :: ResponseCreateParams -> ResponseCreateParams
withLeadingInstructions request = case (request.model, request.instructions) of
    (Just modelName, Just instructionText)
        | instructionsTrailInput modelName
        , not (Text.null (Text.strip instructionText))
        , Nothing <- request.previousResponseId ->
            request
                { Responses.instructions = Nothing
                , Responses.input = Just (ResponseInputItems
                    (leadingInstructionsMessage instructionText : inputItems request.input))
                }
    _ -> request
  where
    inputItems = \case
        Just (ResponseInputItems items) -> items
        Just (ResponseInputText value) -> [message RoleUser value]
        Nothing -> []

-- | The developer message that leads the input in place of @instructions@.
leadingInstructionsMessage :: Text -> ResponseItem
leadingInstructionsMessage = message RoleDeveloper

message :: ResponseRole -> Text -> ResponseItem
message role value = MessageItem ResponseMessage
    { messageId = Nothing
    , role
    , content = MessageContentParts [InputTextPart value Nothing]
    , status = Nothing
    , phase = Nothing
    , passthrough = Nothing
    }
