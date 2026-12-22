module Main.Types exposing (..)

import Api
import Browser
import Browser.Dom
import Browser.Events
import Browser.Navigation as Nav
import Dict
import Json.Decode as Decode
import Time
import Url


type Status
    = Idle
    | Loading String Int
    | Loaded Api.SessionDetail
    | Failed Api.Error


type SessionsStatus
    = SessionsLoading Bool
    | SessionsReady
    | SessionsFailed Api.Error


type LogsStatus
    = LogsIdle
    | LogsLoading Bool
    | LogsReady
    | LogsFailed Api.Error


type CancelStatus
    = CancelIdle
    | CancelConfirming
    | CancelPending
    | CancelFailed Api.Error
    | CancelRequested


type CreateStatus
    = CreateIdle
    | CreateReview
    | CreatePending
    | CreateFailed Api.Error
    | CreateAccepted String
    | CreateUnknown


type ResumeStatus
    = ResumeIdle
    | ResumeConfirming
    | ResumePending String
    | ResumeFailed Api.Error
    | ResumeRetryable Api.Error
    | ResumeRequested String
    | ResumeUnknown String


type Route
    = RouteHome
    | RouteTask String
    | RouteInvalid String


type WorkspaceStatus
    = WorkspaceIdle
    | WorkspaceLoading
    | WorkspaceReady
    | WorkspaceFailed Api.Error


type FileEditStatus
    = FileIdle
    | FileLoading String
    | FileReady
    | FileSaving String
    | FileSaved
    | FileLoadFailed Api.Error
    | FileSaveFailed Api.Error


type InstructionStatus
    = InstructionIdle
    | InstructionPending String
    | InstructionFailed Api.Error
    | InstructionRequested String
    | InstructionUnknown String


type alias AttachmentPreview =
    { url : String
    , name : String
    }


type alias Model =
    { input : String
    , status : Status
    , nextRequest : Int
    , sessions : List Api.SessionSummary
    , unfinishedCount : Int
    , nextCursor : Maybe String
    , sessionsStatus : SessionsStatus
    , sessionsRequest : Int
    , pollRequest : Int
    , pollInFlight : Bool
    , pollFailures : Int
    , pollSkip : Int
    , detailPollFailures : Int
    , detailPollSkip : Int
    , logsPollFailures : Int
    , logsPollSkip : Int
    , pageVisible : Bool
    , logs : List Api.LogEntry
    , logCursor : String
    , logsStatus : LogsStatus
    , logsRequest : Int
    , logsTaskId : Maybe String
    , logsAutoRemaining : Int
    , forceLogScroll : Bool
    , conversationSceneHeight : Float
    , conversationScrollTarget : Maybe ScrollTarget
    , conversationFollowing : Bool
    , conversationScrollObservation : Int
    , conversationScrollRequest : Int
    , conversationScrollContinueLogs : Bool
    , cancelStatus : CancelStatus
    , cancelRequest : Int
    , resumeStatuses : Dict.Dict String ResumeStatus
    , resumeRequest : Int
    , resumeTokens : Dict.Dict String Int
    , instructionDraft : String
    , instructionAttachments : List Api.AttachmentUpload
    , instructionAttachmentsPending : Bool
    , instructionAttachmentRequest : Int
    , instructionModel : String
    , modelMenuOpen : Bool
    , modelDraft : String
    , instructionStatus : InstructionStatus
    , instructionRequest : Int
    , instructionTaskId : Maybe String
    , workspaceEntries : List Api.WorkspaceEntry
    , workspaceStatus : WorkspaceStatus
    , workspaceRequest : Int
    , workspaceTaskId : Maybe String
    , workspaceDir : String
    , selectedFilePath : Maybe String
    , fileContent : String
    , fileBaseline : String
    , fileStatus : FileEditStatus
    , fileRequest : Int
    , createPrompt : String
    , createAttachments : List Api.AttachmentUpload
    , createAttachmentsPending : Bool
    , createAttachmentRequest : Int
    , createRepository : String
    , createModel : String
    , createTimeout : String
    , createStatus : CreateStatus
    , createOpen : Bool
    , recentOpen : Bool
    , lookupOpen : Bool
    , createReturnRecent : Bool
    , sidebarCollapsed : Bool
    , mobileSidebarOpen : Bool
    , isMobile : Bool
    , createRequest : Int
    , refreshRequest : Int
    , refreshing : Bool
    , refreshError : Maybe Api.Error
    , timeZone : Maybe Time.Zone
    , navKey : Maybe Nav.Key
    , currentPath : String
    , attachmentPreview : Maybe AttachmentPreview
    , attachmentPreviewReturnFocus : Maybe String
    }


type Msg
    = InputChanged String
    | CreatePromptChanged String
    | CreateRepositoryChanged String
    | CreateModelChanged String
    | CreateTimeoutChanged String
    | AttachmentsSelected Decode.Value
    | AttachmentsPending Decode.Value
    | RemoveCreateAttachment Int
    | RemoveInstructionAttachment Int
    | OpenAttachmentPreview String String String
    | CloseAttachmentPreview
    | OpenCreate
    | CloseCreate
    | ShowRecentTasks
    | ShowLookup
    | ToggleSidebar
    | CloseMobileSidebar
    | KeyDown String
    | GotViewport Int
    | GotTimeZone Time.Zone
    | NoOp
    | ReviewCreate
    | EditCreate
    | SubmitCreate
    | ConfirmCreate
    | GotCreate Int (Result Api.Error Api.AcceptedTask)
    | Load
    | GotSession Int String (Result Api.Error Api.SessionDetail)
    | RefreshSessions
    | LoadMoreSessions
    | GotSessions Int Bool (Result Api.Error Api.SessionsPage)
    | GotPollSessions Int (Result Api.Error Api.SessionsPage)
    | GotPolledSummary String (Result Api.Error Api.SessionDetail)
    | Poll
    | VisibilityChanged Browser.Events.Visibility
    | LoadLogs
    | LoadNewerLogs
    | GotLogs Int String Bool (Result Api.Error Api.LogsPage)
    | GotConversationScroll ScrollRequest (Result Browser.Dom.Error ScrollMeasurement)
    | GotConversationScrollObserved Int (Result Browser.Dom.Error ScrollMeasurement)
    | ConversationScrolled
    | ConversationLayoutChanged
    | CancelTask
    | ConfirmCancel
    | DismissCancel
    | GotCancel Int String (Result Api.Error Api.CancelTask)
    | ResumeTask
    | ConfirmResume
    | DismissResume
    | GotResume Int String (Result Api.Error Api.ResumeTask)
    | InstructionChanged String
    | InstructionModelChanged String
    | ToggleModelMenu
    | ModelDraftChanged String
    | ApplyModel
    | SelectDefaultModel
    | CloseModelMenu
    | DismissModelMenu
    | DismissInstructionUnknown
    | SendInstruction
    | GotInstruction Int String (Result Api.Error Api.ResumeTask)
    | LoadWorkspace
    | GotWorkspace Int String (Result Api.Error Api.WorkspaceListing)
    | OpenWorkspaceDirectory String
    | LoadWorkspaceFile String
    | GotWorkspaceFile Int String String (Result Api.Error Api.WorkspaceFile)
    | FileContentChanged String
    | DiscardFileDraft
    | SaveFile
    | GotSaveFile Int String (Result Api.Error Api.SaveFile)
    | RefreshSession
    | GotRefresh Int String (Result Api.Error Api.SessionDetail)
    | SelectSession String
    | UrlChanged Url.Url
    | UrlRequested Browser.UrlRequest

type ScrollMode
    = ScrollForce
    | ScrollFollow
    | ScrollLayoutChange


type ScrollTarget
    = ElementScroll
    | WindowScroll


type alias ScrollRequest =
    { requestId : Int
    , taskId : Maybe String
    , continueLogs : Bool
    }


type alias ScrollMeasurement =
    { target : ScrollTarget
    , sceneHeight : Float
    , following : Bool
    }


