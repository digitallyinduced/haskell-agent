module Main (main) where

import Test.Hspec (hspec)

import qualified Agent.OpenAI.AuthSpec as AuthSpec
import qualified Agent.OpenAI.ClientSpec as ClientSpec
import qualified Agent.OpenAI.CredentialSpec as CredentialSpec
import qualified Agent.OpenAI.ErrorSpec as ErrorSpec
import qualified Agent.OpenAI.FunctionalSpec as FunctionalSpec
import qualified Agent.OpenAI.ImageGenerationSpec as ImageGenerationSpec
import qualified Agent.OpenAI.LeadingInstructionsSpec as LeadingInstructionsSpec
import qualified Agent.OpenAI.LoginSpec as LoginSpec
import qualified Agent.OpenAI.LiveSpec as LiveSpec
import qualified Agent.OpenAI.LoopBackendSpec as LoopBackendSpec
import qualified Agent.OpenAI.ModelsClientSpec as ModelsClientSpec
import qualified Agent.OpenAI.ModelsManagerSpec as ModelsManagerSpec
import qualified Agent.OpenAI.ModelsTypesSpec as ModelsTypesSpec
import qualified Agent.OpenAI.CompactionSpec as CompactionSpec
import qualified Agent.OpenAI.CompactionEnvelopeSpec as CompactionEnvelopeSpec
import qualified Agent.OpenAI.CompactionManagerSpec as CompactionManagerSpec
import qualified Agent.OpenAI.CompactionNativeSpec as CompactionNativeSpec
import qualified Agent.OpenAI.RequestIdentitySpec as RequestIdentitySpec
import qualified Agent.OpenAI.RequestSpec as RequestSpec
import qualified Agent.OpenAI.ToolDSLSpec as ToolDSLSpec
import qualified Agent.OpenAI.ToolCatalogSpec as ToolCatalogSpec
import qualified Agent.OpenAI.ToolCatalogRequestSpec as ToolCatalogRequestSpec
import qualified Agent.OpenAI.TranscriptionSpec as TranscriptionSpec
import qualified Agent.OpenAI.TurnStateSpec as TurnStateSpec
import qualified Agent.OpenAI.TurnSpec as TurnSpec
import qualified Agent.OpenAI.ConversationSpec as ConversationSpec
import qualified Agent.OpenAI.UsageSpec as UsageSpec
import qualified Agent.OpenAI.WebSocketClientSpec as WebSocketClientSpec

main :: IO ()
main = hspec do
    AuthSpec.spec
    ClientSpec.spec
    CredentialSpec.spec
    ErrorSpec.spec
    FunctionalSpec.spec
    ImageGenerationSpec.spec
    LeadingInstructionsSpec.spec
    LoginSpec.spec
    LiveSpec.spec
    LoopBackendSpec.spec
    ModelsClientSpec.spec
    ModelsManagerSpec.spec
    ModelsTypesSpec.spec
    CompactionSpec.spec
    CompactionEnvelopeSpec.spec
    CompactionManagerSpec.spec
    CompactionNativeSpec.spec
    RequestIdentitySpec.spec
    RequestSpec.spec
    ToolDSLSpec.spec
    ToolCatalogSpec.spec
    ToolCatalogRequestSpec.spec
    TranscriptionSpec.spec
    TurnStateSpec.spec
    TurnSpec.spec
    ConversationSpec.spec
    UsageSpec.spec
    WebSocketClientSpec.spec
