module Main (main) where

import qualified Agent.ToolDispatchSpec as ToolDispatchSpec
import qualified Agent.Tools.AsyncQuestionsSpec as AsyncQuestionsSpec
import qualified Agent.Tools.CodeMode.HostSpec as CodeModeHostSpec
import qualified Agent.Tools.CodeMode.Haskell.BindingsSpec as HaskellBindingsSpec
import qualified Agent.Tools.CodeMode.Haskell.HostSpec as HaskellHostSpec
import qualified Agent.Tools.CodeMode.ToolSpec as CodeModeToolSpec
import qualified Agent.Tools.CodeMode.ProtocolSpec as CodeModeProtocolSpec
import qualified Agent.Tools.CodeMode.ReturnShapeSpec as ReturnShapeSpec
import qualified Agent.Tools.DangerousSpec as DangerousSpec
import qualified Agent.Tools.EnvironmentSpec as EnvironmentSpec
import qualified Agent.Tools.FileSystem.GrepSpec as GrepSpec
import qualified Agent.Tools.FileSystem.ListDirSpec as ListDirSpec
import qualified Agent.Tools.FileSystem.ReadFileSpec as ReadFileSpec
import qualified Agent.Tools.TranscribeAudioSpec as TranscribeAudioSpec
import qualified Agent.Tools.GhciSpec as GhciSpec
import qualified Agent.Tools.IOSpec as IOSpec
import qualified Agent.Tools.LoopIntegrationSpec as LoopIntegrationSpec
import qualified Agent.Tools.MultiAgentsSpec as MultiAgentsSpec
import qualified Agent.Tools.MultiAgentsSuspensionSpec as MultiAgentsSuspensionSpec
import qualified Agent.Tools.MultiAgentsLoopSpec as MultiAgentsLoopSpec
import qualified Agent.Tools.MultiAgentsExecutionSpec as MultiAgentsExecutionSpec
import qualified Agent.Tools.OutputArtifactSpec as OutputArtifactSpec
import qualified Agent.Tools.OutputArtifactMemorySpec as OutputArtifactMemorySpec
import qualified Agent.Tools.OutputArtifact.RetrievalSpec as OutputArtifactRetrievalSpec
import qualified Agent.Tools.PlanModeSpec as PlanModeSpec
import qualified Agent.Tools.TaskPlanSpec as TaskPlanSpec
import qualified Agent.Tools.SecretSpec as SecretSpec
import qualified Agent.Tools.ShowImageSpec as ShowImageSpec
import qualified Agent.Tools.SubagentLoopSpec as SubagentLoopSpec
import qualified Agent.Tools.ViewImageSpec as ViewImageSpec
import qualified Agent.Tools.RenderChartSpec as RenderChartSpec
import Test.Hspec (hspec)
import qualified Agent.Tools.CodeMode.IsolatedHostSpec as IsolatedHostSpec
import qualified Agent.Tools.CodeMode.IsolatedHostLimitsSpec as IsolatedHostLimitsSpec

main :: IO ()
main = hspec do
    AsyncQuestionsSpec.spec
    IsolatedHostSpec.spec
    IsolatedHostLimitsSpec.spec
    ToolDispatchSpec.spec
    GrepSpec.spec
    ListDirSpec.spec
    ReadFileSpec.spec
    TranscribeAudioSpec.spec
    GhciSpec.spec
    IOSpec.spec
    LoopIntegrationSpec.spec
    MultiAgentsSpec.spec
    MultiAgentsSuspensionSpec.spec
    MultiAgentsLoopSpec.spec
    MultiAgentsExecutionSpec.spec
    OutputArtifactSpec.spec
    OutputArtifactMemorySpec.spec
    OutputArtifactRetrievalSpec.spec
    PlanModeSpec.spec
    TaskPlanSpec.spec
    SecretSpec.spec
    ShowImageSpec.spec
    SubagentLoopSpec.spec
    ViewImageSpec.spec
    RenderChartSpec.spec
    CodeModeHostSpec.spec
    HaskellBindingsSpec.spec
    HaskellHostSpec.spec
    CodeModeToolSpec.spec
    CodeModeProtocolSpec.spec
    ReturnShapeSpec.spec
    DangerousSpec.spec
    EnvironmentSpec.spec
