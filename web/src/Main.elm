port module Main exposing (CancelStatus(..), CreateStatus(..), FileEditStatus(..), InstructionStatus(..), LogsStatus(..), Model, Msg(..), ProjectFilter(..), ResumeStatus(..), ScrollMeasurement, ScrollMode(..), ScrollRequest, ScrollTarget(..), SessionsStatus(..), Status(..), WorkspaceStatus(..), confirmCreate, displayCompactTimestamp, displayTimestamp, encodeDraftForSave, formatCompactTimestamp, formatTimestamp, init, instructionStatusFor, main, nearBottomBefore, nextLogsRequest, resumeStatusFor, shouldFocusTaskDetail, shouldFollowScroll, update, view)

import Api
import Browser
import Browser.Dom
import Browser.Navigation as Nav
import Browser.Events
import Dict
import Json.Decode as Decode
import Json.Encode as Encode
import Html exposing (Html, article, aside, button, details, div, h1, h2, h3, header, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (attribute, autocomplete, autofocus, class, disabled, for, id, placeholder, rows, spellcheck, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Html.Lazy as Lazy
import Platform.Sub as Sub
import Task
import Time
import Url


port conversationScrolled : (Int -> msg) -> Sub msg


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


type ProjectFilter
    = AllProjects
    | GeneralProject
    | RepositoryProject String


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


type ChatEntry
    = ChatAssistant String
    | ChatTool ChatToolEntry
    | ChatEvent String


type ConversationItem
    = ConversationUser Int String String
    | ConversationResume Int String
    | ConversationChat ChatItem
    | ConversationRun Int Api.Attempt Bool


type alias ChatItem =
    { chatTimestamp : String
    , chatSeq : Int
    , chatEntry : ChatEntry
    }


type alias ChatToolEntry =
    { toolId : String
    , toolName : String
    , toolDetail : String
    , toolResult : Maybe String
    , toolIsError : Bool
    }


type InstructionStatus
    = InstructionIdle
    | InstructionPending String
    | InstructionFailed Api.Error
    | InstructionRequested String
    | InstructionUnknown String


type alias Model =
    { input : String
    , status : Status
    , nextRequest : Int
    , sessions : List Api.SessionSummary
    , projectFilter : ProjectFilter
    , nextCursor : Maybe String
    , sessionsStatus : SessionsStatus
    , sessionsRequest : Int
    , pollRequest : Int
    , pollInFlight : Bool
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
    }


type Msg
    = InputChanged String
    | CreatePromptChanged String
    | CreateRepositoryChanged String
    | CreateModelChanged String
    | CreateTimeoutChanged String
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
    | ConfirmCreate
    | GotCreate Int (Result Api.Error Api.AcceptedTask)
    | Load
    | GotSession Int String (Result Api.Error Api.SessionDetail)
    | RefreshSessions
    | LoadMoreSessions
    | GotSessions Int Bool (Result Api.Error Api.SessionsPage)
    | GotPollSessions Int (Result Api.Error Api.SessionsPage)
    | Poll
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
    | SelectProject ProjectFilter
    | UrlChanged Url.Url
    | UrlRequested Browser.UrlRequest


init : () -> ( Model, Cmd Msg )
init _ =
    ( { input = ""
      , status = Idle
      , nextRequest = 0
      , sessions = []
      , projectFilter = AllProjects
      , nextCursor = Nothing
      , sessionsStatus = SessionsLoading False
      , sessionsRequest = 1
      , pollRequest = 0
      , pollInFlight = False
      , logs = []
      , logCursor = ""
      , logsStatus = LogsIdle
      , logsRequest = 0
      , logsTaskId = Nothing
      , logsAutoRemaining = 0
      , forceLogScroll = False
      , conversationSceneHeight = 0
      , conversationScrollTarget = Nothing
      , conversationFollowing = True
      , conversationScrollObservation = 0
      , conversationScrollRequest = 0
      , conversationScrollContinueLogs = False
      , cancelStatus = CancelIdle
      , cancelRequest = 0
      , resumeStatuses = Dict.empty
      , resumeRequest = 0
      , resumeTokens = Dict.empty
      , instructionDraft = ""
      , instructionModel = ""
      , modelMenuOpen = False
      , modelDraft = ""
      , instructionStatus = InstructionIdle
      , instructionRequest = 0
      , instructionTaskId = Nothing
      , workspaceEntries = []
      , workspaceStatus = WorkspaceIdle
      , workspaceRequest = 0
      , workspaceTaskId = Nothing
      , workspaceDir = ""
      , selectedFilePath = Nothing
      , fileContent = ""
      , fileBaseline = ""
      , fileStatus = FileIdle
      , fileRequest = 0
      , createPrompt = ""
      , createRepository = ""
      , createModel = ""
      , createTimeout = ""
      , createStatus = CreateIdle
      , createOpen = False
      , recentOpen = True
      , lookupOpen = False
      , createReturnRecent = False
      , sidebarCollapsed = False
      , mobileSidebarOpen = False
      , isMobile = False
      , createRequest = 0
      , refreshRequest = 0
      , refreshing = False
      , refreshError = Nothing
      , timeZone = Nothing
      , navKey = Nothing
      , currentPath = "/"
      }
    , Cmd.batch
        [ Api.fetchSessions Nothing (GotSessions 1 False)
        , Browser.Dom.getViewport |> Task.perform (\viewport -> GotViewport (round viewport.viewport.width))
        , Time.here |> Task.perform GotTimeZone
        ]
    )


initApp : () -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
initApp _ url key =
    let
        ( base, baseCommand ) =
            init ()

        ( model, routeCommand ) =
            applyRoute url { base | navKey = Just key }
    in
    ( model, Cmd.batch [ baseCommand, routeCommand ] )


applyRoute : Url.Url -> Model -> ( Model, Cmd Msg )
applyRoute url model =
    let
        route =
            routeFromUrl url

        sameTask =
            case route of
                RouteTask taskId ->
                    selectedTaskId model == Just taskId

                RouteHome ->
                    selectedTaskId model == Nothing

                RouteInvalid _ ->
                    False

        mustProtect =
            navigationBlocked model
    in
    if mustProtect && not sameTask then
        ( model, restoreUrl model )

    else
        case route of
            RouteTask taskId ->
                if selectedTaskId model == Just taskId then
                    ( { model | currentPath = url.path }, Cmd.none )

                else
                    let
                        ( loaded, command ) =
                            loadSession model taskId
                    in
                    ( { loaded | currentPath = url.path }, command )

            RouteInvalid rawId ->
                let
                    invalid =
                        invalidTaskIdModel model rawId
                in
                ( { invalid | currentPath = url.path }, Cmd.none )

            RouteHome ->
                let
                    cleared =
                        clearTaskView { model | input = "" }
                in
                ( { cleared
                    | recentOpen = not cleared.createOpen && not cleared.lookupOpen
                    , currentPath = url.path
                  }
                , Cmd.none
                )


routeFromUrl : Url.Url -> Route
routeFromUrl url =
    case String.split "/" url.path of
        [ "", "tasks", taskId ] ->
            if Api.isValidTaskId taskId then
                RouteTask taskId

            else
                RouteInvalid taskId

        [ "" ] ->
            RouteHome

        _ ->
            RouteHome


navigationBlocked : Model -> Bool
navigationBlocked model =
    fileDirty model || model.createStatus == CreatePending || instructionInFlight model


invalidTaskIdModel : Model -> String -> Model
invalidTaskIdModel model rawId =
    let
        cleared =
            clearTaskView model
    in
    { cleared
        | status = Failed Api.InvalidTaskId
        , input = rawId
        , createOpen = False
        , recentOpen = False
        , lookupOpen = False
    }


clearTaskView : Model -> Model
clearTaskView model =
    { model
        | status = Idle
        , logs = []
        , logCursor = ""
        , logsStatus = LogsIdle
        , logsTaskId = Nothing
        , logsAutoRemaining = 0
        , forceLogScroll = False
        , conversationSceneHeight = 0
        , conversationScrollTarget = Nothing
        , conversationFollowing = True
        , conversationScrollObservation = model.conversationScrollObservation + 1
        , conversationScrollRequest = model.conversationScrollRequest + 1
        , conversationScrollContinueLogs = False
        , cancelStatus = CancelIdle
        , instructionDraft = ""
        , instructionModel = ""
        , modelMenuOpen = False
        , modelDraft = ""
        , instructionStatus = InstructionIdle
        , instructionTaskId = Nothing
        , workspaceEntries = []
        , workspaceStatus = WorkspaceIdle
        , workspaceTaskId = Nothing
        , selectedFilePath = Nothing
        , fileContent = ""
        , fileBaseline = ""
        , fileStatus = FileIdle
        , refreshError = Nothing
    }


selectedTaskId : Model -> Maybe String
selectedTaskId model =
    case model.status of
        Loaded detail ->
            Just detail.session.taskId

        Loading taskId _ ->
            Just taskId

        _ ->
            Nothing


restoreUrl : Model -> Cmd Msg
restoreUrl model =
    case model.navKey of
        Just key ->
            Nav.replaceUrl key
                (case selectedTaskId model of
                    Just taskId ->
                        taskPath taskId

                    Nothing ->
                        "/"
                )

        Nothing ->
            Cmd.none


navigateHome : Model -> Cmd Msg
navigateHome model =
    case model.navKey of
        Just key ->
            if model.currentPath == "/" then
                Cmd.none

            else
                Nav.pushUrl key "/"

        Nothing ->
            Cmd.none


taskPath : String -> String
taskPath taskId =
    "/tasks/" ++ taskId


openTask : Model -> String -> ( Model, Cmd Msg )
openTask model taskId =
    if navigationBlocked model then
        ( model, Cmd.none )

    else
        let
            prepared =
                { model
                    | input = taskId
                    , createOpen = False
                    , recentOpen = False
                    , lookupOpen = False
                }
        in
        case model.navKey of
            Just key ->
                if selectedTaskId model == Just taskId then
                    ( model, Cmd.none )

                else
                    ( prepared, Nav.pushUrl key (taskPath taskId) )

            Nothing ->
                loadSession prepared taskId


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        InputChanged value ->
            ( { model | input = value }, Cmd.none )

        UrlChanged url ->
            applyRoute url model

        UrlRequested request ->
            case ( model.navKey, request ) of
                ( Just key, Browser.Internal url ) ->
                    ( model, Nav.pushUrl key (Url.toString url) )

                ( Just _, Browser.External url ) ->
                    ( model, Nav.load url )

                ( Nothing, _ ) ->
                    ( model, Cmd.none )

        CreatePromptChanged value ->
            updateCreateField { model | createPrompt = value }

        CreateRepositoryChanged value ->
            updateCreateField { model | createRepository = value }

        CreateModelChanged value ->
            updateCreateField { model | createModel = value }

        CreateTimeoutChanged value ->
            updateCreateField { model | createTimeout = value }

        OpenCreate ->
            if model.createStatus == CreatePending || model.createOpen || fileDirty model || instructionInFlight model then
                ( model, Cmd.none )

            else
                ( { model | createOpen = True, recentOpen = False, lookupOpen = False, createReturnRecent = model.recentOpen }
                , Cmd.batch [ resetDetailScroll, Browser.Dom.focus "create-prompt" |> Task.attempt (\_ -> NoOp), navigateHome model ]
                )

        ToggleSidebar ->
            if model.isMobile then
                ( { model | mobileSidebarOpen = not model.mobileSidebarOpen }, Cmd.none )

            else
                ( { model | sidebarCollapsed = not model.sidebarCollapsed }, Cmd.none )

        CloseMobileSidebar ->
            ( { model | mobileSidebarOpen = False }, focusSidebarToggle )

        KeyDown key ->
            if key == "Escape" && model.modelMenuOpen then
                ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }, focusModelTrigger )

            else if key == "Escape" && model.isMobile && model.mobileSidebarOpen then
                ( { model | mobileSidebarOpen = False }, focusSidebarToggle )

            else
                ( model, Cmd.none )

        GotTimeZone zone ->
            ( { model | timeZone = Just zone }, Cmd.none )

        GotViewport width ->
            let
                mobile =
                    width <= 900
            in
            ( { model
                | isMobile = mobile
                , mobileSidebarOpen =
                    if mobile then
                        model.mobileSidebarOpen

                    else
                        False
              }
            , Cmd.none
            )

        NoOp ->
            ( model, Cmd.none )

        ShowRecentTasks ->
            if model.createStatus == CreatePending || fileDirty model || instructionInFlight model then
                ( model, Cmd.none )

            else
                ( { model | createOpen = False, recentOpen = True, lookupOpen = False, createStatus = CreateIdle, projectFilter = AllProjects }
                , Cmd.batch [ resetDetailScroll, focusRecentTasks, navigateHome model ]
                )

        ShowLookup ->
            if model.createStatus == CreatePending || fileDirty model || instructionInFlight model then
                ( model, Cmd.none )

            else
                ( { model | createOpen = False, recentOpen = False, lookupOpen = True }
                , Cmd.batch [ resetDetailScroll, focusLookup, navigateHome model ]
                )

        CloseCreate ->
            if model.createStatus == CreatePending || instructionInFlight model then
                ( model, Cmd.none )

            else
                let
                    focusTarget =
                        if model.isMobile || model.sidebarCollapsed then
                            "sidebar-toggle"

                        else
                            "new-task"
                in
                ( { model | createOpen = False, recentOpen = model.createReturnRecent, createStatus = CreateIdle }
                , Cmd.batch [ resetDetailScroll, Browser.Dom.focus focusTarget |> Task.attempt (\_ -> NoOp), navigateHome model ]
                )

        ReviewCreate ->
            if model.createStatus == CreatePending || not model.createOpen then
                ( model, Cmd.none )

            else if createRequestValid model then
                ( { model | createStatus = CreateReview, createOpen = True }, Cmd.none )

            else
                ( { model | createStatus = CreateFailed Api.InvalidTaskRequest, createOpen = True }, Cmd.none )

        EditCreate ->
            case model.createStatus of
                CreateReview ->
                    ( { model | createStatus = CreateIdle }, Cmd.none )

                CreateFailed _ ->
                    ( { model | createStatus = CreateIdle }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ConfirmCreate ->
            let
                ( updated, request ) =
                    confirmCreate model
            in
            case request of
                Nothing ->
                    ( updated, Cmd.none )

                Just taskRequest ->
                    ( updated, Api.startTask taskRequest (GotCreate updated.createRequest) )

        GotCreate requestId result ->
            if requestId /= model.createRequest then
                ( model, Cmd.none )

            else
                case result of
                    Ok accepted ->
                        openTask
                            { model
                                | createStatus = CreateAccepted accepted.taskId
                                , createPrompt = ""
                                , createRepository = ""
                                , createModel = ""
                                , createTimeout = ""
                            }
                            accepted.taskId

                    Err error ->
                        if ambiguousCreateError error then
                            ( { model | createStatus = CreateUnknown }, Cmd.none )

                        else
                            ( { model | createStatus = CreateFailed error }, Cmd.none )

        Load ->
            if navigationBlocked model then
                ( model, Cmd.none )

            else
                let
                    taskId =
                        String.trim model.input
                in
                if not (Api.isValidTaskId taskId) then
                    ( invalidTaskIdModel model taskId, Cmd.none )

                else
                    let
                        ( loaded, command ) =
                            openTask { model | createStatus = CreateIdle } taskId
                    in
                    ( loaded, Cmd.batch [ selectionFocus model, command ] )

        GotSession requestId taskId result ->
            case model.status of
                Loading loadingId activeRequest ->
                    if activeRequest == requestId && loadingId == taskId then
                        let
                            loadedModel =
                                { model
                                    | status =
                                        case result of
                                            Ok detail ->
                                                Loaded detail

                                            Err error ->
                                                Failed error
                                    , sessions =
                                        case result of
                                            Ok detail ->
                                                syncSummary detail model.sessions

                                            Err _ ->
                                                model.sessions
                                    , resumeStatuses =
                                        case result of
                                            Ok detail ->
                                                Dict.update taskId (Maybe.map (reconcileResume detail)) model.resumeStatuses

                                            Err _ ->
                                                model.resumeStatuses
                                    , projectFilter =
                                        case result of
                                            Ok detail ->
                                                filterForRepository detail.session.repository

                                            Err _ ->
                                                model.projectFilter
                                    , forceLogScroll = False
                                  }

                            ( nextModel, scrollCommand ) =
                                case result of
                                    Ok _ ->
                                        requestConversationScroll ScrollForce False loadedModel

                                    Err _ ->
                                        ( loadedModel, Cmd.none )
                        in
                        ( nextModel
                        , case result of
                            Ok _ ->
                                Cmd.batch
                                    [ if shouldFocusTaskDetail model then
                                        focusTaskDetail

                                      else
                                        Cmd.none
                                    , scrollCommand
                                    ]

                            Err _ ->
                                if shouldFocusTaskDetail model then
                                    focusTaskError

                                else
                                    Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        RefreshSessions ->
            let
                requestId =
                    model.sessionsRequest + 1
            in
            ( { model
                | sessionsStatus = SessionsLoading False
                , sessionsRequest = requestId
                , pollRequest = model.pollRequest + 1
                , pollInFlight = False
              }
            , Api.fetchSessions Nothing (GotSessions requestId False)
            )

        LoadMoreSessions ->
            if sessionsLoading model.sessionsStatus then
                ( model, Cmd.none )

            else
                case model.nextCursor of
                    Nothing ->
                        ( model, Cmd.none )

                    Just cursor ->
                        let
                            requestId =
                                model.sessionsRequest + 1
                        in
                        ( { model
                            | sessionsStatus = SessionsLoading True
                            , sessionsRequest = requestId
                            , pollRequest = model.pollRequest + 1
                            , pollInFlight = False
                          }
                        , Api.fetchSessions (Just cursor) (GotSessions requestId True)
                        )
        GotSessions requestId append result ->
            if requestId /= model.sessionsRequest then
                ( model, Cmd.none )

            else
                case result of
                    Ok page ->
                        let
                            items =
                                if append then
                                    model.sessions ++ page.items

                                else
                                    page.items

                            merged =
                                case model.status of
                                    Loaded detail ->
                                        syncSummary detail (mergeRows model.sessions items)

                                    _ ->
                                        mergeRows model.sessions items
                        in
                        ( { model
                            | sessions = merged
                            , nextCursor = page.nextCursor
                            , sessionsStatus = SessionsReady
                          }
                        , Cmd.none
                        )

                    Err error ->
                        ( { model | sessionsStatus = SessionsFailed error }, Cmd.none )

        GotPollSessions requestId result ->
            if requestId /= model.pollRequest then
                ( model, Cmd.none )

            else
                case result of
                    Ok page ->
                        let
                            currentIds =
                                Dict.fromList (List.map (\row -> ( row.taskId, () )) model.sessions)

                            emptyPage =
                                List.isEmpty page.items

                            disjoint =
                                not emptyPage
                                    && not (List.isEmpty model.sessions)
                                    && not (List.any (\row -> Dict.get row.taskId currentIds /= Nothing) page.items)

                            replaceList =
                                emptyPage || disjoint || page.nextCursor == Nothing
                        in
                        ( { model
                            | sessions =
                                if replaceList then
                                    mergeRows model.sessions page.items

                                else
                                    mergePolledSessions model.sessions page.items
                            , sessionsStatus = SessionsReady
                            , nextCursor =
                                if List.isEmpty model.sessions || replaceList then
                                    page.nextCursor

                                else
                                    model.nextCursor
                            , pollInFlight = False
                          }
                        , Cmd.none
                        )

                    Err _ ->
                        ( { model | pollInFlight = False }, Cmd.none )

        Poll ->
            let
                ( withSessions, sessionsCommand ) =
                    if sessionsLoading model.sessionsStatus || model.pollInFlight then
                        ( model, Cmd.none )

                    else
                        let
                            requestId =
                                model.pollRequest + 1
                        in
                        ( { model | pollRequest = requestId, pollInFlight = True }
                        , Api.fetchSessions Nothing (GotPollSessions requestId)
                        )

                ( withDetail, detailCommand ) =
                    case withSessions.status of
                        Loaded detail ->
                            if withSessions.refreshing || withSessions.cancelStatus == CancelPending || resumePending withSessions detail.session.taskId || instructionPending withSessions detail.session.taskId then
                                ( withSessions, Cmd.none )

                            else
                                startRefresh withSessions detail.session.taskId

                        _ ->
                            ( withSessions, Cmd.none )

                ( withLogs, logsCommand ) =
                    case withDetail.status of
                        Loaded detail ->
                            if
                                withDetail.logsTaskId
                                    == Just detail.session.taskId
                                    && logsPollable withDetail.logsStatus
                                    && withDetail.logsAutoRemaining
                                    == 0
                            then
                                loadLogs withDetail detail.session.taskId (Just withDetail.logCursor) True

                            else
                                ( withDetail, Cmd.none )

                        _ ->
                            ( withDetail, Cmd.none )
            in
            ( withLogs, Cmd.batch [ sessionsCommand, detailCommand, logsCommand ] )

        LoadLogs ->
            case model.status of
                Loaded detail ->
                    loadLogs { model | logsAutoRemaining = 0 } detail.session.taskId Nothing False

                _ ->
                    ( model, Cmd.none )

        LoadNewerLogs ->
            case nextLogsRequest model of
                Just ( taskId, since ) ->
                    loadLogs model taskId since True

                Nothing ->
                    ( model, Cmd.none )

        GotLogs requestId taskId append result ->
            if requestId /= model.logsRequest || model.logsTaskId /= Just taskId then
                ( model, Cmd.none )

            else
                case result of
                    Ok page ->
                        let
                            updated =
                                { model
                                    | logs =
                                        if append then
                                            mergeLogs model.logs page.entries

                                        else if List.isEmpty page.entries then
                                            model.logs

                                        else
                                            page.entries
                                    , logCursor = page.nextCursor
                                    , logsStatus = LogsReady
                                    , logsAutoRemaining =
                                        if page.entries == [] || page.nextCursor == model.logCursor then
                                            0

                                        else
                                            model.logsAutoRemaining
                                }
                            consumeForceScroll =
                                updated.forceLogScroll && not (List.isEmpty page.entries)
                            finalModel =
                                if consumeForceScroll then
                                    { updated | forceLogScroll = False }

                                else
                                    updated
                            scrollMode =
                                if not append || consumeForceScroll then
                                    ScrollForce

                                else
                                    ScrollFollow

                            ( scrolledModel, scrollCommand ) =
                                if List.isEmpty page.entries then
                                    ( finalModel, Cmd.none )

                                else
                                    requestConversationScroll scrollMode (finalModel.logsAutoRemaining > 0) finalModel
                        in
                        ( scrolledModel, scrollCommand )

                    Err error ->
                        ( { model | logsStatus = LogsFailed error, logsAutoRemaining = 0 }, Cmd.none )

        GotConversationScroll request result ->
            if request.requestId /= model.conversationScrollRequest || request.taskId /= model.logsTaskId then
                ( model, Cmd.none )

            else
                let
                    withMeasurement =
                        case result of
                            Ok measurement ->
                                { model
                                    | conversationScrollTarget = Just measurement.target
                                    , conversationSceneHeight = measurement.sceneHeight
                                    , conversationFollowing = measurement.following
                                    , conversationScrollContinueLogs = False
                                }

                            Err _ ->
                                { model | conversationScrollContinueLogs = False }
                in
                if request.continueLogs && withMeasurement.logsStatus == LogsReady && withMeasurement.logsAutoRemaining > 0 then
                    case withMeasurement.logsTaskId of
                        Just taskId ->
                            loadLogs
                                { withMeasurement | logsAutoRemaining = withMeasurement.logsAutoRemaining - 1 }
                                taskId
                                (Just withMeasurement.logCursor)
                                True

                        Nothing ->
                            ( withMeasurement, Cmd.none )

                else
                    ( withMeasurement, Cmd.none )

        GotConversationScrollObserved observationId result ->
            if observationId /= model.conversationScrollObservation || model.logsTaskId == Nothing then
                ( model, Cmd.none )

            else
                case result of
                    Ok measurement ->
                        ( { model
                            | conversationScrollTarget = Just measurement.target
                            , conversationSceneHeight = measurement.sceneHeight
                            , conversationFollowing = measurement.following
                          }
                        , Cmd.none
                        )

                    Err _ ->
                        ( model, Cmd.none )

        ConversationScrolled ->
            if model.logsTaskId == Nothing then
                ( model, Cmd.none )

            else
                let
                    observationId =
                        model.conversationScrollObservation + 1
                in
                ( { model | conversationScrollObservation = observationId }
                , observeConversationScroll observationId
                )

        ConversationLayoutChanged ->
            if model.logsTaskId == Nothing then
                ( model, Cmd.none )

            else
                requestConversationScroll ScrollLayoutChange False model

        CancelTask ->
            case model.status of
                Loaded detail ->
                    if cancellable detail.session.state && cancellableAction model.cancelStatus then
                        ( { model | cancelStatus = CancelConfirming }, Cmd.none )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ConfirmCancel ->
            case model.status of
                Loaded detail ->
                    if cancellable detail.session.state && model.cancelStatus == CancelConfirming then
                        let
                            requestId =
                                model.cancelRequest + 1
                        in
                        ( { model
                            | cancelStatus = CancelPending
                            , cancelRequest = requestId
                            , refreshRequest = model.refreshRequest + 1
                            , refreshing = False
                            , refreshError = Nothing
                          }
                        , Api.cancelTask detail.session.taskId (GotCancel requestId detail.session.taskId)
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DismissCancel ->
            case model.cancelStatus of
                CancelConfirming ->
                    ( { model | cancelStatus = CancelIdle }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ResumeTask ->
            case model.status of
                Loaded detail ->
                    if resumable detail.session.state && resumeActionable (resumeStatusFor model detail.session.taskId) then
                        ( { model
                            | resumeStatuses =
                                Dict.insert detail.session.taskId ResumeConfirming model.resumeStatuses
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        ConfirmResume ->
            case model.status of
                Loaded detail ->
                    case ( resumeStatusFor model detail.session.taskId, currentAttemptId detail ) of
                        ( ResumeConfirming, Just baseline ) ->
                            if resumable detail.session.state then
                                let
                                    taskId =
                                        detail.session.taskId

                                    requestId =
                                        model.resumeRequest + 1
                                in
                                ( { model
                                    | resumeStatuses =
                                        Dict.insert taskId (ResumePending baseline) model.resumeStatuses
                                    , resumeRequest = requestId
                                    , resumeTokens =
                                        Dict.insert taskId requestId model.resumeTokens
                                    , refreshRequest = model.refreshRequest + 1
                                    , refreshing = False
                                    , refreshError = Nothing
                                  }
                                , Api.resumeTask taskId (GotResume requestId taskId)
                                )

                            else
                                ( model, Cmd.none )

                        _ ->
                            ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DismissResume ->
            case model.status of
                Loaded detail ->
                    if resumeStatusFor model detail.session.taskId == ResumeConfirming then
                        ( { model
                            | resumeStatuses =
                                Dict.insert detail.session.taskId ResumeIdle model.resumeStatuses
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotResume requestId taskId result ->
            if Dict.get taskId model.resumeTokens /= Just requestId then
                ( model, Cmd.none )

            else
                case Dict.get taskId model.resumeStatuses of
                    Just (ResumePending baseline) ->
                        let
                            rawStatus =
                                case result of
                                    Ok response ->
                                        if response.taskId == taskId then
                                            ResumeRequested response.attemptId

                                        else
                                            ResumeUnknown baseline

                                    Err error ->
                                        resumeErrorStatus baseline error

                            status =
                                case model.status of
                                    Loaded detail ->
                                        if detail.session.taskId == taskId && needsResumeReconciliation rawStatus then
                                            reconcileResume detail rawStatus

                                        else
                                            rawStatus

                                    _ ->
                                        rawStatus

                            updatedModel =
                                { model
                                    | resumeStatuses =
                                        Dict.insert taskId status model.resumeStatuses
                                }
                        in
                        case ( model.status, result ) of
                            ( Loaded detail, Ok response ) ->
                                if detail.session.taskId == taskId && response.taskId == taskId then
                                    let
                                        updated =
                                            if currentAttemptId detail == Just baseline then
                                                applyResumeResponse detail response

                                            else
                                                detail

                                        attemptChanged =
                                            currentAttemptId detail /= currentAttemptId updated
                                        base =
                                            { updatedModel
                                                | status = Loaded updated
                                                , sessions = syncSummary updated model.sessions
                                            }
                                    in
                                    startRefresh
                                        (if attemptChanged then
                                            resetAttemptScopedState base

                                         else
                                            base
                                        )
                                        taskId

                                else
                                    ( updatedModel, Cmd.none )

                            ( Loaded detail, Err error ) ->
                                if detail.session.taskId == taskId && error == Api.TaskNotResumable then
                                    startRefresh updatedModel taskId

                                else
                                    ( updatedModel, Cmd.none )

                            _ ->
                                ( updatedModel, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        InstructionChanged value ->
            case model.instructionStatus of
                InstructionPending _ ->
                    ( model, Cmd.none )

                _ ->
                    ( { model | instructionDraft = value }, Cmd.none )

        InstructionModelChanged value ->
            ( { model | instructionModel = value }, Cmd.none )

        ToggleModelMenu ->
            if model.modelMenuOpen then
                ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }, Cmd.none )

            else
                ( { model | modelMenuOpen = True, modelDraft = model.instructionModel }
                , Browser.Dom.focus "model-draft" |> Task.attempt (\_ -> NoOp)
                )

        ModelDraftChanged value ->
            ( { model | modelDraft = value }, Cmd.none )

        ApplyModel ->
            ( { model
                | instructionModel = String.trim model.modelDraft
                , modelMenuOpen = False
              }
            , focusModelTrigger
            )

        SelectDefaultModel ->
            ( { model | instructionModel = "", modelDraft = "", modelMenuOpen = False }
            , focusModelTrigger
            )

        CloseModelMenu ->
            ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }, Cmd.none )

        DismissModelMenu ->
            ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }
            , focusModelTrigger
            )

        DismissInstructionUnknown ->
            case model.instructionStatus of
                InstructionUnknown _ ->
                    ( { model
                        | instructionStatus = InstructionIdle
                        , instructionTaskId = Nothing
                      }
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        SendInstruction ->
            case model.status of
                Loaded detail ->
                    let
                        taskId =
                            detail.session.taskId

                        prompt =
                            String.trim model.instructionDraft
                    in
                    if
                        resumable detail.session.state
                            && prompt /= ""
                            && String.length prompt <= 131072
                            && not (instructionBlocking model taskId)
                            && not (resumePending model taskId)
                            && model.cancelStatus /= CancelPending
                            && not (fileDirty model)
                    then
                        case currentAttemptId detail of
                            Just baseline ->
                                let
                                    requestId =
                                        model.instructionRequest + 1
                                in
                                ( { model
                                    | instructionStatus = InstructionPending baseline
                                    , instructionRequest = requestId
                                    , instructionTaskId = Just taskId
                                  }
                                , Api.sendInstruction taskId prompt (optionalText model.instructionModel) (GotInstruction requestId taskId)
                                )

                            Nothing ->
                                ( model, Cmd.none )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotInstruction requestId taskId result ->
            if model.instructionRequest /= requestId || model.instructionTaskId /= Just taskId then
                ( model, Cmd.none )

            else
                case model.instructionStatus of
                    InstructionPending baseline ->
                        let
                            rawStatus =
                                case result of
                                    Ok response ->
                                        if response.taskId == taskId then
                                            InstructionRequested response.attemptId

                                        else
                                            InstructionUnknown baseline

                                    Err error ->
                                        instructionErrorStatus baseline error

                            status =
                                case model.status of
                                    Loaded detail ->
                                        if detail.session.taskId == taskId then
                                            reconcileInstruction detail rawStatus

                                        else
                                            rawStatus

                                    _ ->
                                        rawStatus

                            updatedModel =
                                { model | instructionStatus = status }
                        in
                        case ( model.status, result ) of
                            ( Loaded detail, Ok response ) ->
                                if detail.session.taskId == taskId && response.taskId == taskId then
                                    let
                                        attemptChanged =
                                            currentAttemptId detail == Just baseline

                                        updated =
                                            if attemptChanged then
                                                applyResumeResponse detail response

                                            else
                                                detail

                                        base =
                                            { updatedModel
                                                | status = Loaded updated
                                                , sessions = syncSummary updated model.sessions
                                                , instructionDraft = ""
                                            }
                                    in
                                    startRefresh
                                        (if attemptChanged then
                                            resetAttemptScopedState base

                                         else
                                            base
                                        )
                                        taskId

                                else
                                    ( updatedModel, Cmd.none )

                            ( Loaded detail, Err error ) ->
                                if detail.session.taskId == taskId && error == Api.TaskNotResumable then
                                    startRefresh updatedModel taskId

                                else
                                    ( updatedModel, Cmd.none )

                            _ ->
                                ( updatedModel, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        LoadWorkspace ->
            case model.status of
                Loaded detail ->
                    case detail.session.repository of
                        Nothing ->
                            ( model, Cmd.none )

                        Just _ ->
                            let
                                taskId =
                                    detail.session.taskId

                                requestId =
                                    model.workspaceRequest + 1

                                keepDraft =
                                    fileDirty model
                            in
                            ( { model
                                | workspaceRequest = requestId
                                , workspaceTaskId = Just taskId
                                , workspaceDir = ""
                                , workspaceEntries = []
                                , workspaceStatus = WorkspaceLoading
                                , selectedFilePath =
                                    if keepDraft then
                                        model.selectedFilePath

                                    else
                                        Nothing
                                , fileContent =
                                    if keepDraft then
                                        model.fileContent

                                    else
                                        ""
                                , fileBaseline =
                                    if keepDraft then
                                        model.fileBaseline

                                    else
                                        ""
                                , fileStatus = FileIdle
                                , fileRequest = model.fileRequest + 1
                              }
                            , Api.fetchWorkspace taskId "" (GotWorkspace requestId taskId)
                            )

                _ ->
                    ( model, Cmd.none )

        GotWorkspace requestId taskId result ->
            if model.workspaceRequest /= requestId || model.workspaceTaskId /= Just taskId then
                ( model, Cmd.none )

            else
                case result of
                    Ok listing ->
                        ( { model
                            | workspaceEntries = listing.entries
                            , workspaceStatus = WorkspaceReady
                            , fileStatus =
                                if model.fileStatus == FileIdle && model.selectedFilePath /= Nothing && fileDirty model then
                                    FileReady

                                else
                                    model.fileStatus
                          }
                        , Cmd.none
                        )

                    Err error ->
                        ( { model | workspaceStatus = WorkspaceFailed error }, Cmd.none )

        OpenWorkspaceDirectory path ->
            if fileDirty model then
                ( model, Cmd.none )

            else
                case model.status of
                Loaded detail ->
                    let
                        taskId =
                            detail.session.taskId

                        requestId =
                            model.workspaceRequest + 1
                    in
                    ( { model
                        | workspaceRequest = requestId
                        , workspaceTaskId = Just taskId
                        , workspaceDir = path
                        , workspaceEntries = []
                        , workspaceStatus = WorkspaceLoading
                        , selectedFilePath = Nothing
                        , fileContent = ""
                        , fileBaseline = ""
                        , fileStatus = FileIdle
                        , fileRequest = model.fileRequest + 1
                      }
                    , Api.fetchWorkspace taskId path (GotWorkspace requestId taskId)
                    )

                _ ->
                    ( model, Cmd.none )

        LoadWorkspaceFile path ->
            if fileDirty model && model.selectedFilePath /= Just path then
                ( model, Cmd.none )

            else
                case model.status of
                    Loaded detail ->
                        let
                            taskId =
                                detail.session.taskId
                        in
                        if model.workspaceTaskId /= Just taskId then
                            ( model, Cmd.none )

                        else
                            let
                                requestId =
                                    model.fileRequest + 1

                                keepDraft =
                                    fileDirty model
                            in
                            ( { model
                                | fileRequest = requestId
                                , selectedFilePath = Just path
                                , fileContent =
                                    if keepDraft then
                                        model.fileContent

                                    else
                                        ""
                                , fileBaseline =
                                    if keepDraft then
                                        model.fileBaseline

                                    else
                                        ""
                                , fileStatus = FileLoading path
                              }
                            , Api.fetchWorkspaceFile taskId path (GotWorkspaceFile requestId taskId path)
                            )

                    _ ->
                        ( model, Cmd.none )

        GotWorkspaceFile requestId taskId path result ->
            if model.fileRequest /= requestId || model.selectedFilePath /= Just path || model.workspaceTaskId /= Just taskId then
                ( model, Cmd.none )

            else
                case result of
                    Ok file ->
                        ( { model
                            | fileContent = file.content
                            , fileBaseline = file.content
                            , fileStatus = FileReady
                          }
                        , Cmd.none
                        )

                    Err error ->
                        ( { model | fileStatus = FileLoadFailed error }, Cmd.none )

        FileContentChanged value ->
            if not (fileEditable model) then
                ( model, Cmd.none )

            else
                ( { model
                    | fileContent = value
                    , fileStatus =
                        case model.fileStatus of
                            FileSaving snapshot ->
                                FileSaving snapshot

                            _ ->
                                FileReady
                  }
                , Cmd.none
                )

        DiscardFileDraft ->
            ( { model
                | selectedFilePath = Nothing
                , fileContent = ""
                , fileBaseline = ""
                , fileStatus = FileIdle
                , fileRequest = model.fileRequest + 1
              }
            , Cmd.none
            )

        SaveFile ->
            case ( model.status, model.selectedFilePath ) of
                ( Loaded detail, Just path ) ->
                    if fileDirty model && fileEditable model && model.workspaceStatus == WorkspaceReady && model.workspaceTaskId == Just detail.session.taskId && not (fileSaving model) && detail.session.repository /= Nothing then
                        let
                            taskId =
                                detail.session.taskId

                            requestId =
                                model.fileRequest + 1

                            snapshot =
                                model.fileContent
                        in
                        ( { model
                            | fileRequest = requestId
                            , fileStatus = FileSaving snapshot
                          }
                        , Api.saveWorkspaceFile
                            taskId
                            { path = path
                            , content = encodeDraftForSave model.fileBaseline snapshot
                            , expectedContent = model.fileBaseline
                            }
                            (GotSaveFile requestId taskId)
                        )

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        GotSaveFile requestId taskId result ->
            if model.workspaceTaskId /= Just taskId then
                ( model, Cmd.none )

            else
                case model.fileStatus of
                    FileSaving snapshot ->
                        if requestId /= model.fileRequest then
                            ( model, Cmd.none )

                        else
                            case result of
                                Ok _ ->
                                    let
                                        savedContent =
                                            encodeDraftForSave model.fileBaseline snapshot

                                        editedDuringSave =
                                            model.fileContent /= snapshot

                                        updated =
                                            { model
                                                | fileBaseline = savedContent
                                                , fileContent =
                                                    if editedDuringSave then
                                                        model.fileContent

                                                    else
                                                        savedContent
                                              }
                                    in
                                    ( { updated
                                        | fileStatus =
                                            if fileDirty updated then
                                                FileReady

                                            else
                                                FileSaved
                                      }
                                    , Cmd.none
                                    )

                                Err error ->
                                    ( { model | fileStatus = FileSaveFailed error }, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        GotCancel requestId taskId result ->
            if requestId /= model.cancelRequest then
                ( model, Cmd.none )

            else
                case model.status of
                    Loaded detail ->
                        if detail.session.taskId == taskId then
                            case result of
                                Ok response ->
                                    let
                                        updated =
                                            applyCancelResponse detail response
                                    in
                                    startRefresh
                                        { model
                                            | status = Loaded updated
                                            , cancelStatus = CancelRequested
                                            , sessions = syncSummary updated model.sessions
                                        }
                                        taskId

                                Err error ->
                                    if error == Api.TaskNotCancellable then
                                        startRefresh { model | cancelStatus = CancelFailed error } taskId

                                    else
                                        ( { model | cancelStatus = CancelFailed error }, Cmd.none )

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        RefreshSession ->
            case model.status of
                Loaded detail ->
                    if model.refreshing || model.cancelStatus == CancelPending || resumePending model detail.session.taskId || instructionPending model detail.session.taskId then
                        ( model, Cmd.none )

                    else
                        startRefresh model detail.session.taskId

                _ ->
                    ( model, Cmd.none )

        GotRefresh requestId taskId result ->
            if requestId /= model.refreshRequest then
                ( model, Cmd.none )

            else
                case model.status of
                    Loaded detail ->
                        if detail.session.taskId == taskId then
                            case result of
                                Ok refreshed ->
                                    let
                                        retainedDetail =
                                            if refreshed == detail then
                                                detail

                                            else
                                                refreshed

                                        resetCancel =
                                            currentAttemptId detail /= currentAttemptId retainedDetail

                                        becameTerminal =
                                            not (resumable detail.session.state) && resumable retainedDetail.session.state
                                    in
                                    let
                                        base =
                                            { model
                                                | status = Loaded retainedDetail
                                                , resumeStatuses =
                                                    Dict.update taskId (Maybe.map (reconcileResume retainedDetail)) model.resumeStatuses
                                                , instructionStatus =
                                                    reconcileInstruction retainedDetail model.instructionStatus
                                                , refreshing = False
                                                , refreshError = Nothing
                                                , sessions = syncSummary retainedDetail model.sessions
                                            }

                                        afterReset =
                                            if resetCancel then
                                                resetAttemptScopedState base

                                            else
                                                base

                                        updatedModel =
                                            if becameTerminal then
                                                { afterReset | forceLogScroll = True }

                                            else
                                                afterReset

                                        ( nextModel, scrollCommand ) =
                                            if becameTerminal then
                                                requestConversationScroll ScrollForce False updatedModel

                                            else
                                                ( updatedModel, Cmd.none )
                                    in
                                    ( nextModel, scrollCommand )

                                Err error ->
                                    ( { model
                                        | refreshing = False
                                        , refreshError = Just error
                                      }
                                    , Cmd.none
                                    )

                        else
                            ( { model | refreshing = False }, Cmd.none )

                    _ ->
                        ( { model | refreshing = False }, Cmd.none )

        SelectProject filter ->
            if navigationBlocked model then
                ( model, Cmd.none )

            else
                case filter of
                    AllProjects ->
                        ( { model
                            | projectFilter = AllProjects
                            , createOpen = False
                            , recentOpen = True
                            , lookupOpen = False
                            , createStatus = CreateIdle
                          }
                        , Cmd.batch [ resetDetailScroll, focusRecentTasks, navigateHome model ]
                        )

                    _ ->
                        case latestSessionFor filter model.sessions of
                            Just summary ->
                                let
                                    ( loaded, command ) =
                                        openTask
                                            { model
                                                | projectFilter = filter
                                                , createStatus = CreateIdle
                                            }
                                            summary.taskId
                                in
                                ( loaded, Cmd.batch [ selectionFocus model, command ] )

                            Nothing ->
                                ( { model
                                    | projectFilter = filter
                                    , createOpen = False
                                    , recentOpen = True
                                    , lookupOpen = False
                                    , createStatus = CreateIdle
                                  }
                                , Cmd.batch [ resetDetailScroll, focusRecentTasks ]
                                )

        SelectSession taskId ->
            if model.createStatus == CreatePending then
                ( model, Cmd.none )

            else
                if fileDirty model then
                    ( model, Cmd.none )

                else
                    let
                        ( loaded, command ) =
                            openTask { model | input = taskId, createStatus = CreateIdle } taskId
                    in
                    ( loaded, Cmd.batch [ selectionFocus model, command ] )


loadSession : Model -> String -> ( Model, Cmd Msg )
loadSession model taskId =
    let
        requestId =
            model.nextRequest + 1
    in
    ( { model
        | input = taskId
        , status = Loading taskId requestId
        , nextRequest = requestId
        , logs = []
        , logCursor = ""
        , logsStatus = LogsLoading False
        , logsTaskId = Just taskId
        , logsRequest = model.logsRequest + 1
        , logsAutoRemaining = 19
        , forceLogScroll = False
        , conversationSceneHeight = 0
        , conversationScrollTarget = Nothing
        , conversationFollowing = True
        , conversationScrollObservation = model.conversationScrollObservation + 1
        , conversationScrollRequest = model.conversationScrollRequest + 1
        , conversationScrollContinueLogs = False
        , cancelStatus = CancelIdle
        , cancelRequest = model.cancelRequest + 1
        , instructionDraft = ""
        , instructionModel = ""
        , modelMenuOpen = False
        , modelDraft = ""
        , instructionStatus = InstructionIdle
        , instructionRequest = model.instructionRequest + 1
        , instructionTaskId = Nothing
        , workspaceEntries = []
        , workspaceStatus = WorkspaceIdle
        , workspaceRequest = model.workspaceRequest + 1
        , workspaceTaskId = Nothing
        , workspaceDir = ""
        , selectedFilePath = Nothing
        , fileContent = ""
        , fileBaseline = ""
        , fileStatus = FileIdle
        , fileRequest = model.fileRequest + 1
        , refreshRequest = model.refreshRequest + 1
        , refreshing = False
        , refreshError = Nothing
        , createOpen = False
        , recentOpen = False
        , lookupOpen = False
        , mobileSidebarOpen = False
      }
    , Cmd.batch
        [ resetDetailScroll
        , Api.fetchSession taskId (GotSession requestId taskId)
        , Api.fetchLogs taskId Nothing (GotLogs (model.logsRequest + 1) taskId False)
        ]
    )


currentAttemptId : Api.SessionDetail -> Maybe String
currentAttemptId detail =
    Maybe.map .attemptId (Api.currentAttempt detail)


resumePromptText : String
resumePromptText =
    "Continue the previous task from where it stopped."


resumable : String -> Bool
resumable state =
    state == "succeeded" || state == "failed" || state == "cancelled"


resumeActionable : ResumeStatus -> Bool
resumeActionable status =
    case status of
        ResumeIdle ->
            True

        ResumeRetryable _ ->
            True

        _ ->
            False


resumePending : Model -> String -> Bool
resumePending model taskId =
    case resumeStatusFor model taskId of
        ResumePending _ ->
            True

        _ ->
            False


resumeStatusFor : Model -> String -> ResumeStatus
resumeStatusFor model taskId =
    Maybe.withDefault ResumeIdle (Dict.get taskId model.resumeStatuses)


instructionStatusFor : Model -> String -> InstructionStatus
instructionStatusFor model taskId =
    if model.instructionTaskId == Just taskId then
        model.instructionStatus

    else
        InstructionIdle


instructionPending : Model -> String -> Bool
instructionPending model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            True

        _ ->
            False


instructionBlocking : Model -> String -> Bool
instructionBlocking model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            True

        InstructionUnknown _ ->
            True

        _ ->
            False


instructionInFlight : Model -> Bool
instructionInFlight model =
    case selectedTaskId model of
        Just taskId ->
            instructionBlocking model taskId

        Nothing ->
            False


sessionMatchesFilter : ProjectFilter -> Api.SessionSummary -> Bool
sessionMatchesFilter filter summary =
    case ( filter, summary.repository ) of
        ( AllProjects, _ ) ->
            True

        ( GeneralProject, Nothing ) ->
            True

        ( RepositoryProject repository, Just candidate ) ->
            repository == candidate

        _ ->
            False


filteredSessions : Model -> List Api.SessionSummary
filteredSessions model =
    List.filter (sessionMatchesFilter model.projectFilter) model.sessions


latestSessionFor : ProjectFilter -> List Api.SessionSummary -> Maybe Api.SessionSummary
latestSessionFor filter sessions =
    List.head (List.filter (sessionMatchesFilter filter) sessions)


filterForRepository : Maybe String -> ProjectFilter
filterForRepository repository =
    case repository of
        Nothing ->
            GeneralProject

        Just name ->
            RepositoryProject name


projectLabel : ProjectFilter -> String
projectLabel filter =
    case filter of
        AllProjects ->
            "All tasks"

        GeneralProject ->
            "General"

        RepositoryProject repository ->
            repository


projectFilters : List Api.SessionSummary -> List ProjectFilter
projectFilters sessions =
    let
        addFilter summary existing =
            let
                filter =
                    case summary.repository of
                        Nothing ->
                            GeneralProject

                        Just repository ->
                            RepositoryProject repository
            in
            if List.member filter existing then
                existing

            else
                existing ++ [ filter ]
    in
    List.sortBy (String.toLower << projectLabel) (List.foldl addFilter [] sessions)


fileDirty : Model -> Bool
fileDirty model =
    case model.selectedFilePath of
        Nothing ->
            False

        Just _ ->
            if model.fileContent == model.fileBaseline then
                False

            else if hasMixedLineEndings model.fileBaseline then
                normalizeNewlines model.fileContent /= normalizeNewlines model.fileBaseline

            else
                encodeDraftForSave model.fileBaseline model.fileContent /= model.fileBaseline


type LineEndingStyle
    = UnixLineEndings
    | WindowsLineEndings
    | MixedLineEndings


hasMixedLineEndings : String -> Bool
hasMixedLineEndings value =
    lineEndingStyle value == MixedLineEndings


lineEndingStyle : String -> LineEndingStyle
lineEndingStyle value =
    let
        crlf =
            occurrenceCount "\r\n" value

        lf =
            occurrenceCount "\n" value

        cr =
            occurrenceCount "\r" value
    in
    if crlf > 0 && lf == crlf && cr == crlf then
        WindowsLineEndings

    else if cr == 0 then
        UnixLineEndings

    else
        MixedLineEndings


occurrenceCount : String -> String -> Int
occurrenceCount needle haystack =
    max 0 (List.length (String.split needle haystack) - 1)


normalizeNewlines : String -> String
normalizeNewlines value =
    String.replace "\r" "\n" (String.replace "\r\n" "\n" value)


encodeDraftForSave : String -> String -> String
encodeDraftForSave baseline draft =
    case lineEndingStyle baseline of
        WindowsLineEndings ->
            String.join "\r\n" (String.split "\n" (normalizeNewlines draft))

        UnixLineEndings ->
            normalizeNewlines draft

        MixedLineEndings ->
            normalizeNewlines draft


resetAttemptScopedState : Model -> Model
resetAttemptScopedState model =
    let
        keepDraft =
            fileDirty model
    in
    { model
        | resumeStatuses =
            case selectedTaskId model of
                Just taskId ->
                    case Dict.get taskId model.resumeStatuses of
                        Just (ResumePending _) ->
                            Dict.insert taskId ResumeIdle model.resumeStatuses

                        _ ->
                            model.resumeStatuses

                Nothing ->
                    model.resumeStatuses
        , resumeTokens =
            case selectedTaskId model of
                Just taskId ->
                    Dict.remove taskId model.resumeTokens

                Nothing ->
                    model.resumeTokens
        , cancelStatus = CancelIdle
        , cancelRequest = model.cancelRequest + 1
        , forceLogScroll = False
        , workspaceStatus = WorkspaceIdle
        , workspaceEntries = []
        , workspaceTaskId = Nothing
        , workspaceRequest = model.workspaceRequest + 1
        , selectedFilePath =
            if keepDraft then
                model.selectedFilePath

            else
                Nothing
        , fileContent =
            if keepDraft then
                model.fileContent

            else
                ""
        , fileBaseline =
            if keepDraft then
                model.fileBaseline

            else
                ""
        , fileStatus = FileIdle
        , fileRequest = model.fileRequest + 1
    }


fileEditable : Model -> Bool
fileEditable model =
    case model.fileStatus of
        FileReady ->
            True

        FileSaved ->
            True

        FileSaving _ ->
            True

        FileSaveFailed _ ->
            True

        _ ->
            False


fileSaving : Model -> Bool
fileSaving model =
    case model.fileStatus of
        FileSaving _ ->
            True

        _ ->
            False


cancellable : String -> Bool
cancellable state =
    state == "queued" || state == "starting" || state == "running"


cancellableAction : CancelStatus -> Bool
cancellableAction status =
    case status of
        CancelIdle ->
            True

        CancelFailed _ ->
            True

        _ ->
            False


mergePolledSessions : List Api.SessionSummary -> List Api.SessionSummary -> List Api.SessionSummary
mergePolledSessions current pageItems =
    let
        currentById =
            Dict.fromList (List.map (\row -> ( row.taskId, row )) current)

        pageIds =
            Dict.fromList (List.map (\row -> ( row.taskId, () )) pageItems)

        mergedPage =
            List.map
                (\row ->
                    case Dict.get row.taskId currentById of
                        Just existing ->
                            if isNewer row.updatedAt existing.updatedAt then
                                row

                            else
                                existing

                        Nothing ->
                            row
                )
                pageItems

        rest =
            List.filter (\row -> Dict.get row.taskId pageIds == Nothing) current
    in
    mergedPage ++ rest


mergeRows : List Api.SessionSummary -> List Api.SessionSummary -> List Api.SessionSummary
mergeRows current =
    let
        byTask =
            List.foldl
                (\row index ->
                    case Dict.get row.taskId index of
                        Just existing ->
                            if isNewer row.updatedAt existing.updatedAt then
                                Dict.insert row.taskId row index

                            else
                                index

                        Nothing ->
                            Dict.insert row.taskId row index
                )
                Dict.empty
                current
    in
    List.map
        (\row ->
            case Dict.get row.taskId byTask of
                Just existing ->
                    if isNewer row.updatedAt existing.updatedAt then
                        row

                    else
                        existing

                Nothing ->
                    row
        )


syncSummary : Api.SessionDetail -> List Api.SessionSummary -> List Api.SessionSummary
syncSummary detail =
    List.map
        (\summary ->
            if summary.taskId == detail.session.taskId && not (isNewer summary.updatedAt detail.session.updatedAt) then
                { summary
                    | state = detail.session.state
                    , updatedAt = detail.session.updatedAt
                }

            else
                summary
        )


isNewer : String -> String -> Bool
isNewer candidate baseline =
    case ( normalizeTimestamp candidate, normalizeTimestamp baseline ) of
        ( Just candidateValue, Just baselineValue ) ->
            candidateValue > baselineValue

        _ ->
            False


normalizeTimestamp : String -> Maybe String
normalizeTimestamp value =
    if not (String.endsWith "Z" value) then
        Nothing

    else
        case String.split "T" (String.slice 0 -1 value) of
            [ date, time ] ->
                case String.split "." time of
                    [ whole ] ->
                        Just (date ++ "T" ++ whole ++ "." ++ String.repeat 12 "0" ++ "Z")

                    [ whole, fraction ] ->
                        Just
                            (date
                                ++ "T"
                                ++ whole
                                ++ "."
                                ++ String.padRight 12 '0' (String.left 12 fraction)
                                ++ "Z"
                            )

                    _ ->
                        Nothing

            _ ->
                Nothing


needsResumeReconciliation : ResumeStatus -> Bool
needsResumeReconciliation status =
    case status of
        ResumeRequested _ ->
            True

        ResumeUnknown _ ->
            True

        _ ->
            False


reconcileResume : Api.SessionDetail -> ResumeStatus -> ResumeStatus
reconcileResume detail status =
    case status of
        ResumeRequested attemptId ->
            if List.any (\attempt -> attempt.attemptId == attemptId) detail.attempts then
                ResumeIdle

            else
                status

        ResumeUnknown baseline ->
            case currentAttemptId detail of
                Just attemptId ->
                    if attemptId /= baseline then
                        ResumeIdle

                    else
                        status

                Nothing ->
                    status

        ResumeFailed error ->
            if error == Api.TaskNotResumable && resumable detail.session.state then
                ResumeRetryable error

            else
                status

        ResumeRetryable error ->
            if resumable detail.session.state then
                status

            else
                ResumeFailed error

        _ ->
            status


resumeErrorStatus : String -> Api.Error -> ResumeStatus
resumeErrorStatus baseline error =
    case error of
        Api.BackendUnavailable ->
            ResumeUnknown baseline

        Api.InvalidResponse ->
            ResumeUnknown baseline

        Api.BackendError status ->
            if status >= 500 then
                ResumeUnknown baseline

            else
                ResumeFailed error

        Api.ResumeOutcomeUnknown ->
            ResumeUnknown baseline

        _ ->
            ResumeFailed error


reconcileInstruction : Api.SessionDetail -> InstructionStatus -> InstructionStatus
reconcileInstruction detail status =
    case status of
        InstructionRequested attemptId ->
            if List.any (\attempt -> attempt.attemptId == attemptId) detail.attempts then
                InstructionIdle

            else
                status

        InstructionUnknown _ ->
            status

        _ ->
            status


instructionErrorStatus : String -> Api.Error -> InstructionStatus
instructionErrorStatus baseline error =
    case error of
        Api.BackendUnavailable ->
            InstructionUnknown baseline

        Api.InvalidResponse ->
            InstructionUnknown baseline

        Api.BackendError status ->
            if status >= 500 then
                InstructionUnknown baseline

            else
                InstructionFailed error

        Api.ResumeOutcomeUnknown ->
            InstructionUnknown baseline

        _ ->
            InstructionFailed error


applyResumeResponse : Api.SessionDetail -> Api.ResumeTask -> Api.SessionDetail
applyResumeResponse detail response =
    let
        session =
            detail.session
    in
    { detail
        | session = { session | state = response.state }
        , attempts =
            if List.any (\attempt -> attempt.attemptId == response.attemptId) detail.attempts then
                List.map
                    (\attempt ->
                        if attempt.attemptId == response.attemptId then
                            { attempt | state = response.state }

                        else
                            attempt
                    )
                    detail.attempts

            else
                detail.attempts
                    ++ [ { attemptId = response.attemptId
                         , state = response.state
                         , step = Nothing
                         , prompt = Nothing
                         , startedAt = Nothing
                         , finishedAt = Nothing
                         }
                       ]
    }


applyCancelResponse : Api.SessionDetail -> Api.CancelTask -> Api.SessionDetail
applyCancelResponse detail response =
    let
        session =
            detail.session
    in
    { detail
        | session = { session | state = response.state }
        , attempts =
            List.map
                (\attempt ->
                    if attempt.attemptId == response.attemptId then
                        { attempt | state = response.state }

                    else
                        attempt
                )
                detail.attempts
    }


startRefresh : Model -> String -> ( Model, Cmd Msg )
startRefresh model taskId =
    let
        requestId =
            model.refreshRequest + 1
    in
    ( { model
        | refreshRequest = requestId
        , refreshing = True
        , refreshError = Nothing
      }
    , Api.fetchSession taskId (GotRefresh requestId taskId)
    )


nextLogsRequest : Model -> Maybe ( String, Maybe String )
nextLogsRequest model =
    case ( model.logsTaskId, model.logsStatus ) of
        ( Just taskId, LogsReady ) ->
            Just ( taskId, Just model.logCursor )

        _ ->
            Nothing


loadLogs : Model -> String -> Maybe String -> Bool -> ( Model, Cmd Msg )
loadLogs model taskId since append =
    let
        requestId =
            model.logsRequest + 1
    in
    ( { model
        | logs =
            if append then
                model.logs

            else
                []
        , logCursor =
            if append then
                model.logCursor

            else
                ""
        , logsStatus = LogsLoading append
        , logsRequest = requestId
        , logsTaskId = Just taskId
      }
    , Api.fetchLogs taskId since (GotLogs requestId taskId append)
    )


mergeLogs : List Api.LogEntry -> List Api.LogEntry -> List Api.LogEntry
mergeLogs existing incoming =
    if List.isEmpty incoming then
        existing

    else
        let
            merged =
                List.foldl (\entry index -> Dict.insert entry.seq entry index) Dict.empty (existing ++ incoming)
                    |> Dict.values
        in
        if merged == existing then
            existing

        else
            merged


logsPollable : LogsStatus -> Bool
logsPollable status =
    case status of
        LogsReady ->
            True

        LogsFailed Api.LogCursorExpired ->
            False

        LogsFailed _ ->
            True

        _ ->
            False


logsLoading : LogsStatus -> Bool
logsLoading status =
    case status of
        LogsLoading _ ->
            True

        _ ->
            False


sessionsLoading : SessionsStatus -> Bool
sessionsLoading status =
    case status of
        SessionsLoading _ ->
            True

        _ ->
            False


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


requestConversationScroll : ScrollMode -> Bool -> Model -> ( Model, Cmd Msg )
requestConversationScroll mode continueLogs model =
    let
        pendingContinue =
            model.conversationScrollContinueLogs || continueLogs

        request =
            { requestId = model.conversationScrollRequest + 1
            , taskId = model.logsTaskId
            , continueLogs = pendingContinue
            }
    in
    ( { model
        | conversationScrollRequest = request.requestId
        , conversationScrollContinueLogs = pendingContinue
      }
    , scrollConversation mode request model.conversationScrollTarget model.conversationFollowing model.conversationSceneHeight
    )


scrollConversation : ScrollMode -> ScrollRequest -> Maybe ScrollTarget -> Bool -> Float -> Cmd Msg
scrollConversation mode request previousTarget previousFollowing previousSceneHeight =
    Browser.Dom.getViewportOf "conversation-scroll"
        |> Task.andThen
            (\info ->
                if info.scene.height > info.viewport.height + 1 then
                    let
                        follow =
                            shouldFollowScroll mode previousTarget previousFollowing ElementScroll previousSceneHeight info
                    in
                    (if follow then
                        Browser.Dom.setViewportOf "conversation-scroll" 0 info.scene.height

                     else
                        Task.succeed ()
                    )
                        |> Task.map (\_ -> { target = ElementScroll, sceneHeight = info.scene.height, following = follow })

                else
                    Browser.Dom.getViewport
                        |> Task.andThen
                            (\windowInfo ->
                                let
                                    follow =
                                        shouldFollowScroll mode previousTarget previousFollowing WindowScroll previousSceneHeight windowInfo
                                in
                                (if follow then
                                    Browser.Dom.setViewport 0 windowInfo.scene.height

                                 else
                                    Task.succeed ()
                                )
                                    |> Task.map (\_ -> { target = WindowScroll, sceneHeight = windowInfo.scene.height, following = follow })
                            )
            )
        |> Task.attempt (GotConversationScroll request)


observeConversationScroll : Int -> Cmd Msg
observeConversationScroll observationId =
    Browser.Dom.getViewportOf "conversation-scroll"
        |> Task.andThen
            (\info ->
                if info.scene.height > info.viewport.height + 1 then
                    Task.succeed
                        { target = ElementScroll
                        , sceneHeight = info.scene.height
                        , following = nearBottomBefore info.scene.height info
                        }

                else
                    Browser.Dom.getViewport
                        |> Task.map
                            (\windowInfo ->
                                { target = WindowScroll
                                , sceneHeight = windowInfo.scene.height
                                , following = nearBottomBefore windowInfo.scene.height windowInfo
                                }
                            )
            )
        |> Task.attempt (GotConversationScrollObserved observationId)


shouldFollowScroll : ScrollMode -> Maybe ScrollTarget -> Bool -> ScrollTarget -> Float -> Browser.Dom.Viewport -> Bool
shouldFollowScroll mode previousTarget previousFollowing target previousSceneHeight info =
    mode == ScrollForce
        || (case previousTarget of
                Nothing ->
                    True

                Just previous ->
                    if previous == target then
                        nearBottomBefore (baselineFor mode previousSceneHeight info) info

                    else
                        previousFollowing
           )


baselineFor : ScrollMode -> Float -> Browser.Dom.Viewport -> Float
baselineFor mode previousSceneHeight info =
    case mode of
        ScrollLayoutChange ->
            min previousSceneHeight info.scene.height

        _ ->
            previousSceneHeight


nearBottomBefore : Float -> Browser.Dom.Viewport -> Bool
nearBottomBefore previousSceneHeight info =
    previousSceneHeight <= 0
        || info.viewport.y + info.viewport.height >= previousSceneHeight - 80


focusModelTrigger : Cmd Msg
focusModelTrigger =
    Browser.Dom.focus "model-trigger" |> Task.attempt (\_ -> NoOp)


focusSidebarToggle : Cmd Msg
focusSidebarToggle =
    Browser.Dom.focus "topbar-sidebar-toggle" |> Task.attempt (\_ -> NoOp)


focusTaskDetail : Cmd Msg
focusTaskDetail =
    Browser.Dom.focus "task-detail-heading" |> Task.attempt (\_ -> NoOp)


focusRecentTasks : Cmd Msg
focusRecentTasks =
    Browser.Dom.focus "recent-tasks-heading" |> Task.attempt (\_ -> NoOp)


focusLookup : Cmd Msg
focusLookup =
    Browser.Dom.focus "task-id" |> Task.attempt (\_ -> NoOp)


focusTaskError : Cmd Msg
focusTaskError =
    Browser.Dom.focus "task-error" |> Task.attempt (\_ -> NoOp)


shouldFocusTaskDetail : Model -> Bool
shouldFocusTaskDetail model =
    not (model.createOpen || model.recentOpen || model.lookupOpen)


resetDetailScroll : Cmd Msg
resetDetailScroll =
    Cmd.batch
        [ Browser.Dom.setViewportOf "detail-body" 0 0 |> Task.attempt (\_ -> NoOp)
        , Browser.Dom.setViewportOf "conversation-scroll" 0 0 |> Task.attempt (\_ -> NoOp)
        ]


selectionFocus : Model -> Cmd Msg
selectionFocus model =
    if model.isMobile && model.mobileSidebarOpen then
        focusSidebarToggle

    else
        Cmd.none


view : Model -> Html Msg
view model =
    let
        sidebarOpen =
            if model.isMobile then
                model.mobileSidebarOpen

            else
                not model.sidebarCollapsed

        pageClass =
            String.join " "
                ([ "page" ]
                    ++ [ if sidebarOpen then
                            "sidebar-expanded"

                         else
                            "sidebar-collapsed"
                       ]
                )

        conversationOpen =
            not model.createOpen
                && not model.recentOpen
                && not model.lookupOpen
                && (case model.status of
                        Loaded _ ->
                            True

                        _ ->
                            False
                   )
    in
    div [ class "app-shell" ]
        [ div [ class pageClass ]
            [ aside [ id "task-sidebar", class "sidebar" ]
                [ div [ class "sidebar-controls" ]
                    [ button
                        [ id "sidebar-toggle"
                        , class "icon-button"
                        , type_ "button"
                        , onClick ToggleSidebar
                        , attribute "aria-controls" "task-sidebar"
                        , attribute "aria-expanded"
                            (if sidebarOpen then
                                "true"

                             else
                                "false"
                            )
                        , attribute "aria-label"
                            (if sidebarOpen then
                                "Collapse sidebar"

                             else
                                "Expand sidebar"
                            )
                        , Html.Attributes.title
                            (if sidebarOpen then
                                "Collapse sidebar"

                             else
                                "Expand sidebar"
                            )
                        ]
                        [ span [ attribute "aria-hidden" "true" ] [ text (if sidebarOpen then "«" else "»") ] ]
                    , div [ class "sidebar-brand" ]
                        [ h1 [] [ text "home-agents" ] ]
                    ]
                , div [ class "sidebar-content" ]
                    [ nav [ class "sidebar-nav", attribute "aria-label" "Task navigation" ]
                        [ navItem model "new-task" "＋" "New task" model.createOpen OpenCreate
                        , navItem model "recent-tasks" "☷" "Recent tasks" model.recentOpen ShowRecentTasks
                        , navItem model "task-lookup" "⌕" "Task ID lookup" model.lookupOpen ShowLookup
                        ]
                    , if sidebarOpen then
                        viewSidebarPreview model

                      else
                        text ""
                    ]
                ]
            , if model.isMobile && model.mobileSidebarOpen then
                div [ class "sidebar-backdrop", onClick CloseMobileSidebar ] []

              else
                text ""
            , main_
                ([ id "detail-pane", class "detail" ]
                    ++ (if model.isMobile && model.mobileSidebarOpen then
                            [ attribute "inert" "" ]

                        else
                            []
                       )
                )
                [ viewTopbar model
                , div
                    [ id "detail-body"
                    , class
                        (if conversationOpen then
                            "detail-body conversation-body"

                         else
                            "detail-body"
                        )
                    ]
                    (viewAcceptedNotice model
                        ++ [ if model.createOpen then
                                viewCreate model

                             else if model.recentOpen then
                                viewSessions model

                             else if model.lookupOpen then
                                viewLookup model

                             else
                                viewStatus model
                           ]
                    )
                ]
            ]
        ]


viewTopbar : Model -> Html Msg
viewTopbar model =
    let
        sidebarOpen =
            if model.isMobile then
                model.mobileSidebarOpen

            else
                not model.sidebarCollapsed

        title =
            case model.status of
                Loaded detail ->
                    Maybe.withDefault "General" detail.session.repository

                _ ->
                    case model.projectFilter of
                        AllProjects ->
                            "home-agents"

                        filter ->
                            projectLabel filter
    in
    header [ class "topbar" ]
        [ button
            [ id "topbar-sidebar-toggle"
            , class "icon-button"
            , type_ "button"
            , onClick ToggleSidebar
            , attribute "aria-controls" "task-sidebar"
            , attribute "aria-expanded"
                (if sidebarOpen then
                    "true"

                 else
                    "false"
                )
            , attribute "aria-label"
                (if sidebarOpen then
                    "Hide sidebar"

                 else
                    "Show sidebar"
                )
            , Html.Attributes.title
                (if sidebarOpen then
                    "Hide sidebar"

                 else
                    "Show sidebar"
                )
            ]
            [ span [ attribute "aria-hidden" "true" ] [ text "☰" ] ]
        , button
            [ class "icon-button"
            , type_ "button"
            , onClick ShowLookup
            , disabled (fileDirty model)
            , attribute "aria-label" "Task ID lookup"
            , Html.Attributes.title "Task ID lookup"
            ]
            [ span [ attribute "aria-hidden" "true" ] [ text "⌕" ] ]
        , div [ class "topbar-title" ]
            [ span [ class "project-badge", attribute "aria-hidden" "true" ] [ text "◆" ]
            , strong [] [ text title ]
            ]
        , div [ class "topbar-actions" ]
            [ button
                [ class "topbar-action"
                , type_ "button"
                , onClick OpenCreate
                , disabled (model.createStatus == CreatePending || fileDirty model)
                ]
                [ text "New task" ]
            ]
        ]


navItem : Model -> String -> String -> String -> Bool -> Msg -> Html Msg
navItem model elementId icon label active msg =
    button
        [ id elementId
        , class
            (if active then
                "nav-item active"

             else
                "nav-item"
            )
        , type_ "button"
        , onClick msg
        , attribute "aria-current"
            (if active then
                "page"

             else
                "false"
            )
        , attribute "aria-label" label
        , disabled (model.createStatus == CreatePending || fileDirty model)
        , Html.Attributes.title label
        ]
        [ span [ class "nav-icon", attribute "aria-hidden" "true" ] [ text icon ]
        , span [ class "nav-label" ] [ text label ]
        ]


viewSidebarPreview : Model -> Html Msg
viewSidebarPreview model =
    let
        visible =
            filteredSessions model

        projects =
            projectFilters model.sessions
    in
    section [ class "sidebar-preview" ]
        [ h2 [] [ text "Projects" ]
        , if List.isEmpty projects then
            p [ class "hint" ] [ text "No projects yet." ]

          else
            ul [ class "preview-list" ]
                (List.map
                    (\filter ->
                        li []
                            [ button
                                [ class
                                    (if model.projectFilter == filter then
                                        "project-item active"

                                     else
                                        "project-item"
                                    )
                                , type_ "button"
                                , onClick (SelectProject filter)
                                , disabled (fileDirty model)
                                ]
                                [ span [ class "preview-title" ] [ text (projectLabel filter) ] ]
                            ]
                    )
                    projects
                )
        , h2 [] [ text "Recent" ]
        , if List.isEmpty visible then
            p [ class "hint" ] [ text "No tasks yet." ]

          else
            ul [ class "preview-list" ] (List.map (viewPreviewItem model) (List.take 4 visible))
        , button [ class "secondary", onClick ShowRecentTasks ] [ text "View all tasks" ]
        ]


viewPreviewItem : Model -> Api.SessionSummary -> Html Msg
viewPreviewItem model summary =
    li []
        [ button
            [ class "preview-item"
            , type_ "button"
            , onClick (SelectSession summary.taskId)
            , disabled (fileDirty model)
            ]
            [ span [ class "preview-state" ] [ text summary.state ]
            , span [ class "preview-title" ] [ text summary.promptExcerpt ]
            ]
        ]


viewLookup : Model -> Html Msg
viewLookup model =
    section [ class "lookup-pane" ]
        [ h2 [] [ text "Task ID lookup" ]
        , label [ for "task-id" ] [ text "Task ID" ]
        , div [ class "lookup-row" ]
            [ input
                [ id "task-id"
                , type_ "text"
                , value model.input
                , onInput InputChanged
                , placeholder "task-..."
                , autocomplete False
                , spellcheck False
                ]
                []
            , button
                [ onClick Load
                , disabled (String.trim model.input == "" || model.createStatus == CreatePending)
                ]
                [ text "Load" ]
            ]
        ]

confirmCreate : Model -> ( Model, Maybe Api.TaskRequest )
confirmCreate model =
    case model.createStatus of
        CreateReview ->
            let
                prompt =
                    String.trim model.createPrompt
            in
            if not (createRequestValid model) then
                ( { model | createStatus = CreateFailed Api.InvalidTaskRequest }, Nothing )

            else
                let
                    requestId =
                        model.createRequest + 1
                in
                ( { model
                    | createStatus = CreatePending
                    , createRequest = requestId
                  }
                , Just
                    { prompt = prompt
                    , repository = optionalText model.createRepository
                    , model = optionalText model.createModel
                    , resources = createResources model
                    }
                )

        _ ->
            ( model, Nothing )


updateCreateField : Model -> ( Model, Cmd Msg )
updateCreateField model =
    let
        nextStatus =
            case model.createStatus of
                CreatePending ->
                    CreatePending

                CreateUnknown ->
                    CreateUnknown

                _ ->
                    CreateIdle
    in
    ( { model | createStatus = nextStatus }, Cmd.none )


ambiguousCreateError : Api.Error -> Bool
ambiguousCreateError error =
    case error of
        Api.BackendUnavailable ->
            True

        Api.InvalidResponse ->
            True

        Api.BackendError status ->
            status >= 500

        _ ->
            False


createRequestValid : Model -> Bool
createRequestValid model =
    let
        prompt =
            String.trim model.createPrompt
    in
    prompt
        /= ""
        && String.length prompt
        <= 131072
        && resourceIsValid model.createTimeout


resourceIsValid : String -> Bool
resourceIsValid value =
    case String.trim value of
        "" ->
            True

        text ->
            case String.toInt text of
                Just intValue ->
                    intValue > 0 && intValue <= maxResourceValue

                Nothing ->
                    False


maxResourceValue : Int
maxResourceValue =
    86400


createResources : Model -> Maybe Api.Resources
createResources model =
    let
        timeout =
            optionalInt model.createTimeout
    in
    if timeout == Nothing then
        Nothing

    else
        Just
            { cpu = Nothing
            , memoryMiB = Nothing
            , timeoutSeconds = timeout
            }


optionalInt : String -> Maybe Int
optionalInt value =
    String.trim value
        |> String.toInt


optionalText : String -> Maybe String
optionalText value =
    let
        trimmed =
            String.trim value
    in
    if trimmed == "" then
        Nothing

    else
        Just trimmed


viewAcceptedNotice : Model -> List (Html Msg)
viewAcceptedNotice model =
    if model.createOpen then
        []

    else
        case model.createStatus of
        CreateAccepted taskId ->
            [ div [ class "notice" ]
                [ text ("Task accepted: " ++ taskId)
                , button [ class "secondary", onClick (SelectSession taskId) ] [ text "Load task" ]
                ]
            ]

        _ ->
            []


viewCreate : Model -> Html Msg
viewCreate model =
    section [ class "create" ]
        [ div [ class "section-heading" ]
            [ h2 [] [ text "Create task" ]
            , button [ class "secondary", type_ "button", onClick CloseCreate, disabled (model.createStatus == CreatePending) ] [ text "Cancel" ]
            ]
        , case model.createStatus of
            CreateAccepted taskId ->
                div [ class "notice" ]
                    [ text ("Task accepted: " ++ taskId)
                    , button [ class "secondary", onClick (SelectSession taskId) ] [ text "Load task" ]
                    ]

            CreateUnknown ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Task acceptance unknown" ]
                    , p [] [ text "The request may have succeeded. Check the task list; do not resend it automatically." ]
                    , button [ class "secondary", onClick RefreshSessions ] [ text "Refresh tasks" ]
                    ]

            _ ->
                text ""
        , case model.createStatus of
            CreateReview ->
                viewCreateReview model

            CreatePending ->
                p [ class "hint" ] [ text "Creating task..." ]

            CreateUnknown ->
                text ""

            _ ->
                viewCreateForm model
        ]


viewCreateForm : Model -> Html Msg
viewCreateForm model =
    div []
        [ label [ for "create-prompt" ] [ text "Prompt" ]
        , textarea
            [ id "create-prompt"
            , autofocus True
            , rows 5
            , value model.createPrompt
            , onInput CreatePromptChanged
            , placeholder "Describe the task"
            ]
            []
        , label [ for "create-repository" ] [ text "Repository (allowlist ID; optional)" ]
        , input
            [ id "create-repository"
            , type_ "text"
            , value model.createRepository
            , onInput CreateRepositoryChanged
            , placeholder "server default"
            ]
            []
        , label [ for "create-model" ] [ text "Model (optional)" ]
        , input
            [ id "create-model"
            , type_ "text"
            , value model.createModel
            , onInput CreateModelChanged
            , placeholder "server default"
            ]
            []
        , label [ for "create-timeout" ] [ text "Timeout (seconds; optional)" ]
        , input
            [ id "create-timeout"
            , type_ "text"
            , attribute "inputmode" "numeric"
            , value model.createTimeout
            , onInput CreateTimeoutChanged
            , placeholder "server default"
            ]
            []
        , p [ class "hint" ] [ text ("Enter 1-" ++ String.fromInt maxResourceValue ++ " seconds, or leave blank for the server default.") ]
        , p [ class "hint" ] [ text "CPU and memory overrides are not applied by the runner." ]
        , case model.createStatus of
            CreateFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot create task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            _ ->
                text ""
        , div [ class "actions" ]
            [ button [ onClick ReviewCreate ] [ text "Review task" ]
            , case model.createStatus of
                CreateFailed _ ->
                    button [ class "secondary", onClick EditCreate ] [ text "Edit task" ]

                _ ->
                    text ""
            ]
        ]


viewCreateReview : Model -> Html Msg
viewCreateReview model =
    div []
        [ Html.node "dl" []
            [ definitionPreformatted "Prompt" (String.trim model.createPrompt)
            , definition "Repository" (Maybe.withDefault "server default" (optionalText model.createRepository))
            , definition "Model" (Maybe.withDefault "server default" (optionalText model.createModel))
            , definition "Timeout (seconds)" (Maybe.withDefault "server default" (Maybe.map String.fromInt (optionalInt model.createTimeout)))
            ]
        , div [ class "actions" ]
            [ button [ onClick ConfirmCreate ] [ text "Create task" ]
            , button [ class "secondary", onClick EditCreate ] [ text "Edit task" ]
            ]
        ]


viewSessions : Model -> Html Msg
viewSessions model =
    let
        visible =
            filteredSessions model

        heading =
            if model.projectFilter == AllProjects then
                "Recent tasks"

            else
                projectLabel model.projectFilter

        countLabel =
            if List.length visible == 1 then
                "1 task"

            else
                String.fromInt (List.length visible) ++ " tasks"
    in
    section [ class "sessions" ]
        [ div [ class "sessions-header" ]
            [ div [ class "sessions-title" ]
                [ h2 [ id "recent-tasks-heading", attribute "tabindex" "-1" ] [ text heading ]
                , p [ class "sessions-subtitle" ] [ text countLabel ]
                ]
            , button
                [ class "secondary"
                , onClick RefreshSessions
                , disabled (sessionsLoading model.sessionsStatus)
                ]
                [ text "Refresh" ]
            ]
        , case model.sessionsStatus of
            SessionsFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot load tasks" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            _ ->
                text ""
        , if List.isEmpty visible then
            viewEmptySessions model

          else
            ul [ class "session-list" ] (List.map (viewSessionSummary model) visible)
        , case model.nextCursor of
            Just _ ->
                button
                    [ class "secondary load-more"
                    , onClick LoadMoreSessions
                    , disabled (sessionsLoading model.sessionsStatus)
                    ]
                    [ text "Load more" ]

            Nothing ->
                text ""
        ]


viewEmptySessions : Model -> Html Msg
viewEmptySessions model =
    case model.sessionsStatus of
        SessionsLoading _ ->
            p [ class "hint" ] [ text "Loading tasks..." ]

        SessionsFailed _ ->
            p [ class "hint" ] [ text "No tasks available." ]

        SessionsReady ->
            div []
                [ p [ class "hint" ] [ text "No tasks recorded." ]
                , button [ class "secondary", onClick OpenCreate ] [ text "New task" ]
                ]


viewSessionSummary : Model -> Api.SessionSummary -> Html Msg
viewSessionSummary model summary =
    li []
        [ button
            [ class "session-link"
            , type_ "button"
            , onClick (SelectSession summary.taskId)
            , disabled (model.createStatus == CreatePending || fileDirty model)
            , Html.Attributes.title summary.updatedAt
            ]
            [ span [ class "task-row-main" ]
                [ span [ class "session-prompt task-prompt" ] [ text summary.promptExcerpt ]
                , span [ class "session-meta task-meta" ]
                    [ span [ class "state task-state" ]
                        [ span [ class ("task-state-dot " ++ stateClass summary.state) ] []
                        , text (stateLabel summary.state)
                        ]
                    , if summary.client.label == "unknown" then
                        text ""

                      else
                        span [ class "task-client" ] [ text summary.client.label ]
                    , case summary.repository of
                        Just repository ->
                            span [ class "task-repository" ] [ text repository ]

                        Nothing ->
                            text ""
                    , span [ class "session-id task-id" ] [ text summary.taskId ]
                    ]
                ]
            , span [ class "task-time", Html.Attributes.title summary.updatedAt ] [ text (displayCompactTimestamp model.timeZone summary.updatedAt) ]
            ]
        ]


stateLabel : String -> String
stateLabel state =
    case state of
        "succeeded" ->
            "Succeeded"

        "failed" ->
            "Failed"

        "running" ->
            "Running"

        "queued" ->
            "Queued"

        "cancelling" ->
            "Cancelling"

        "cancelled" ->
            "Cancelled"

        "interrupted" ->
            "Interrupted"

        other ->
            other


stateClass : String -> String
stateClass state =
    "state-" ++ state


formatTimestamp : Time.Zone -> String -> String
formatTimestamp zone value =
    formatTimestampWithSeconds True zone value


formatCompactTimestamp : Time.Zone -> String -> String
formatCompactTimestamp zone value =
    formatTimestampWithSeconds False zone value


displayTimestamp : Maybe Time.Zone -> String -> String
displayTimestamp maybeZone value =
    case maybeZone of
        Just zone ->
            formatTimestamp zone value

        Nothing ->
            value


displayCompactTimestamp : Maybe Time.Zone -> String -> String
displayCompactTimestamp maybeZone value =
    case maybeZone of
        Just zone ->
            formatCompactTimestamp zone value

        Nothing ->
            legacyDisplayTimestamp value


legacyDisplayTimestamp : String -> String
legacyDisplayTimestamp value =
    case String.split "T" value of
        [ date, time ] ->
            date ++ " " ++ String.left 5 time

        _ ->
            value


formatTimestampWithSeconds : Bool -> Time.Zone -> String -> String
formatTimestampWithSeconds includeSeconds zone value =
    case parseUtcTimestamp value of
        Just posix ->
            let
                year =
                    String.padLeft 4 '0' (String.fromInt (Time.toYear zone posix))

                month =
                    pad2 (monthNumber (Time.toMonth zone posix))

                day =
                    pad2 (Time.toDay zone posix)

                hour =
                    pad2 (Time.toHour zone posix)

                minute =
                    pad2 (Time.toMinute zone posix)

                second =
                    pad2 (Time.toSecond zone posix)

                clock =
                    if includeSeconds then
                        hour ++ ":" ++ minute ++ ":" ++ second

                    else
                        hour ++ ":" ++ minute
            in
            year ++ "-" ++ month ++ "-" ++ day ++ " " ++ clock

        Nothing ->
            value


pad2 : Int -> String
pad2 value =
    String.padLeft 2 '0' (String.fromInt value)


monthNumber : Time.Month -> Int
monthNumber month =
    case month of
        Time.Jan ->
            1

        Time.Feb ->
            2

        Time.Mar ->
            3

        Time.Apr ->
            4

        Time.May ->
            5

        Time.Jun ->
            6

        Time.Jul ->
            7

        Time.Aug ->
            8

        Time.Sep ->
            9

        Time.Oct ->
            10

        Time.Nov ->
            11

        Time.Dec ->
            12


parseUtcTimestamp : String -> Maybe Time.Posix
parseUtcTimestamp value =
    if not (String.endsWith "Z" value) then
        Nothing

    else
        case String.split "T" (String.dropRight 1 value) of
            [ datePart, timePart ] ->
                case String.split "-" datePart of
                    [ yearPart, monthPart, dayPart ] ->
                        Maybe.map3
                            (\year month day -> ( year, month, day ))
                            (parseFixedDigits 4 yearPart)
                            (parseFixedDigits 2 monthPart)
                            (parseFixedDigits 2 dayPart)
                            |> Maybe.andThen
                                (\( year, month, day ) ->
                                    parseTimePart timePart
                                        |> Maybe.andThen
                                            (\( hour, minute, second ) ->
                                                if validDate year month day && validTime hour minute second then
                                                    Just
                                                        (Time.millisToPosix
                                                            ((((daysFromCivil year month day * 24 + hour) * 60 + minute) * 60 + second) * 1000)
                                                        )

                                                else
                                                    Nothing
                                            )
                                )

                    _ ->
                        Nothing

            _ ->
                Nothing


parseTimePart : String -> Maybe ( Int, Int, Int )
parseTimePart timePart =
    case String.split ":" timePart of
        [ hourPart, minutePart, secondPart ] ->
            case String.split "." secondPart of
                [ secondOnly ] ->
                    Maybe.map3
                        (\hour minute second -> ( hour, minute, second ))
                        (parseFixedDigits 2 hourPart)
                        (parseFixedDigits 2 minutePart)
                        (parseFixedDigits 2 secondOnly)

                [ secondOnly, fraction ] ->
                    if String.isEmpty fraction || not (String.all Char.isDigit fraction) then
                        Nothing

                    else
                        Maybe.map3
                            (\hour minute second -> ( hour, minute, second ))
                            (parseFixedDigits 2 hourPart)
                            (parseFixedDigits 2 minutePart)
                            (parseFixedDigits 2 secondOnly)

                _ ->
                    Nothing

        _ ->
            Nothing


parseFixedDigits : Int -> String -> Maybe Int
parseFixedDigits width raw =
    if String.length raw == width && String.all Char.isDigit raw then
        String.toInt raw

    else
        Nothing


validDate : Int -> Int -> Int -> Bool
validDate year month day =
    year >= 1 && month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth year month


validTime : Int -> Int -> Int -> Bool
validTime hour minute second =
    hour >= 0 && hour <= 23 && minute >= 0 && minute <= 59 && second >= 0 && second <= 59


daysInMonth : Int -> Int -> Int
daysInMonth year month =
    case month of
        1 ->
            31

        2 ->
            if isLeapYear year then
                29

            else
                28

        3 ->
            31

        4 ->
            30

        5 ->
            31

        6 ->
            30

        7 ->
            31

        8 ->
            31

        9 ->
            30

        10 ->
            31

        11 ->
            30

        12 ->
            31

        _ ->
            0


isLeapYear : Int -> Bool
isLeapYear year =
    modBy 4 year == 0 && (modBy 100 year /= 0 || modBy 400 year == 0)


daysFromCivil : Int -> Int -> Int -> Int
daysFromCivil year month day =
    let
        adjustedYear =
            if month <= 2 then
                year - 1

            else
                year

        era =
            adjustedYear // 400

        yearOfEra =
            adjustedYear - era * 400

        adjustedMonth =
            if month > 2 then
                month - 3

            else
                month + 9

        dayOfYear =
            (153 * adjustedMonth + 2) // 5 + day - 1

        dayOfEra =
            yearOfEra * 365 + yearOfEra // 4 - yearOfEra // 100 + dayOfYear
    in
    era * 146097 + dayOfEra - 719468


timeElement : Maybe Time.Zone -> String -> Html msg
timeElement maybeZone timestamp =
    Html.node "time"
        [ Html.Attributes.title timestamp
        , attribute "datetime" timestamp
        ]
        [ text (displayTimestamp maybeZone timestamp) ]


optionalTimeElement : Maybe Time.Zone -> String -> Maybe String -> Html msg
optionalTimeElement maybeZone fallback maybeTimestamp =
    case maybeTimestamp of
        Just timestamp ->
            timeElement maybeZone timestamp

        Nothing ->
            text fallback


viewStatus : Model -> Html Msg
viewStatus model =
    case model.status of
        Idle ->
            p [ class "hint" ] [ text "Enter a task ID to inspect its current state and attempt history." ]

        Loading taskId _ ->
            p [ class "hint" ] [ text ("Loading " ++ taskId ++ "...") ]

        Failed error ->
            div [ id "task-error", class "error", attributeRole "alert", attribute "tabindex" "-1" ]
                [ strong [] [ text "Cannot load task" ]
                , p [] [ text (Api.errorMessage error) ]
                ]

        Loaded detail ->
            viewSession model detail


viewSession : Model -> Api.SessionDetail -> Html Msg
viewSession model detail =
    section [ class "conversation-view" ]
        [ div [ id "conversation-scroll", class "conversation-scroll" ]
            [ div [ class "content-column" ]
                [ h2 [ id "task-detail-heading", class "sr-only", attribute "tabindex" "-1" ]
                    [ text "Task" ]
                , div [ class "state-row project-meta task-summary" ]
                    [ span [ class "state" ] [ text detail.session.state ]
                    , span [] [ text detail.session.taskId ]
                    , span [] [ text ("client: " ++ detail.session.client.label) ]
                    , button
                        [ class "link-button"
                        , onClick RefreshSession
                        , disabled
                            (model.refreshing
                                || model.cancelStatus
                                == CancelPending
                                || resumePending model detail.session.taskId
                                || instructionPending model detail.session.taskId
                            )
                        ]
                        [ text
                            (if model.refreshing then
                                "Refreshing..."

                             else
                                "Refresh"
                            )
                        ]
                    ]
                , case model.refreshError of
                    Just error ->
                        div [ class "error", attributeRole "alert" ]
                            [ strong [] [ text "Cannot refresh task" ]
                            , p [] [ text (Api.errorMessage error) ]
                            ]

                    Nothing ->
                        text ""
                , div [ class "conversation-section" ]
                    [ h3 [] [ text "Conversation" ]
                    , Lazy.lazy3 viewConversation model.timeZone detail model.logs
                    , case model.logsStatus of
                        LogsFailed error ->
                            div [ class "conversation-error error", attributeRole "alert" ]
                                [ strong [] [ text "Cannot load conversation" ]
                                , p [] [ text (Api.errorMessage error) ]
                                , button [ class "secondary", onClick LoadLogs ] [ text "Reload conversation" ]
                                ]

                        _ ->
                            text ""
                    ]
                , viewCancel model detail
                , details [ class "task-details" ]
                    [ summary [] [ text "Task details" ]
                    , Html.node "dl" []
                        [ definitionTimestamp model.timeZone "Created" detail.session.createdAt
                        , definitionTimestamp model.timeZone "Updated" detail.session.updatedAt
                        , definition "Repository" (Maybe.withDefault "none" detail.session.repository)
                        ]
                    , h3 [] [ text "Changed files" ]
                    , if List.isEmpty detail.changedFiles then
                        p [ class "hint" ] [ text "No changed files." ]

                      else
                        ul [ class "files" ] (List.map (\file -> li [] [ text file ]) detail.changedFiles)
                    , p [ class "cursor" ] [ text ("Log cursor: " ++ detail.logCursor) ]
                    , h3 [] [ text "Raw logs" ]
                    , viewLogs model detail.session.taskId
                    , div [ class "task-resume" ]
                        [ h3 [] [ text "Resume" ]
                        , viewResume model detail
                        ]
                    ]
                , if detail.session.repository == Nothing then
                    text ""

                  else
                    div [ class "workspace-section" ]
                        [ h3 [] [ text "Workspace" ]
                        , viewFiles model detail
                        ]
                ]
            ]
        , viewComposer model detail
        ]


viewTimeline : Model -> Api.SessionDetail -> Html Msg
viewTimeline model detail =
    let
        attempts =
            detail.attempts

        lastIndex =
            List.length attempts - 1
    in
    if List.isEmpty attempts then
        p [ class "hint" ] [ text "No attempts recorded." ]

    else
        div [ class "timeline" ]
            (List.indexedMap (viewTimelineItem model detail lastIndex) attempts)


viewTimelineItem : Model -> Api.SessionDetail -> Int -> Int -> Api.Attempt -> Html Msg
viewTimelineItem model detail lastIndex index attempt =
    let
        prompt =
            Maybe.withDefault "Instruction not recorded" attempt.prompt

        isResume =
            attempt.prompt == Just resumePromptText
    in
    div [ class "timeline-item" ]
        ((if index == 0 then
            []

         else if isResume then
            [ div [ class "timeline-event" ]
                [ span [ class "timeline-label" ] [ text "Resume" ]
                , span [] [ text "Continuation requested for this task." ]
                ]
            ]

         else
            [ div [ class "message user-message" ]
                [ span [ class "message-label" ] [ text "You" ]
                , p [] [ text prompt ]
                ]
            ]
         )
            ++ [ viewRunCard model.timeZone detail (index == lastIndex) (index + 1) attempt ]
        )


viewRunCard : Maybe Time.Zone -> Api.SessionDetail -> Bool -> Int -> Api.Attempt -> Html Msg
viewRunCard maybeZone detail current number attempt =
    article [ class ("attempt run-card" ++ (if current then " current" else "")) ]
        [ div [ class "run-heading" ]
            [ strong [] [ text ("Run #" ++ String.fromInt number) ]
            , span [ class "state" ] [ text attempt.state ]
            , if current then
                span [ class "current-badge" ] [ text "current" ]

              else
                text ""
            ]
        , if current && not (List.isEmpty detail.changedFiles) then
            ul [ class "run-files" ] (List.map (\file -> li [] [ text file ]) detail.changedFiles)

          else
            text ""
        , details [ class "run-details" ]
            [ summary [] [ text "Execution details" ]
            , p [] [ text ("Attempt: " ++ attempt.attemptId) ]
            , p [ class "attempt-step" ] [ text ("step: " ++ Maybe.withDefault "not reported" attempt.step) ]
            , p [ class "attempt-times" ]
                [ text "started: "
                , optionalTimeElement maybeZone "not started" attempt.startedAt
                , text " / finished: "
                , optionalTimeElement maybeZone "not finished" attempt.finishedAt
                ]
            , button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]
            ]
        ]


viewComposer : Model -> Api.SessionDetail -> Html Msg
viewComposer model detail =
    div [ class "composer-shell" ]
        [ viewInstructions model detail ]



viewCancel : Model -> Api.SessionDetail -> Html Msg
viewCancel model detail =
    if not (cancellable detail.session.state) then
        case model.cancelStatus of
            CancelRequested ->
                p [ class "notice" ] [ text ("Cancellation accepted. Current state: " ++ detail.session.state) ]

            CancelFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot cancel task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            _ ->
                text ""

    else
        case model.cancelStatus of
            CancelIdle ->
                div [ class "actions" ]
                    [ button [ class "danger", onClick CancelTask ] [ text "Cancel task" ]
                    ]

            CancelConfirming ->
                div [ class "actions" ]
                    [ span [] [ text "Cancel this task?" ]
                    , button [ class "danger", onClick ConfirmCancel ] [ text "Confirm cancel" ]
                    , button [ class "secondary", onClick DismissCancel ] [ text "Keep running" ]
                    ]

            CancelPending ->
                p [ class "hint" ] [ text "Requesting cancellation..." ]

            CancelFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot cancel task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    , button [ class "secondary", onClick CancelTask ] [ text "Try again" ]
                    ]

            CancelRequested ->
                p [ class "notice" ] [ text ("Cancellation accepted. Current state: " ++ detail.session.state) ]


viewResume : Model -> Api.SessionDetail -> Html Msg
viewResume model detail =
    let
        status =
            resumeStatusFor model detail.session.taskId
    in
    if not (resumable detail.session.state) then
        case status of
            ResumeRequested attemptId ->
                p [ class "notice" ]
                    [ text ("Resume accepted for " ++ attemptId ++ ". Current state: " ++ detail.session.state) ]

            ResumePending _ ->
                p [ class "hint" ] [ text "Starting a new attempt..." ]

            ResumeFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeRetryable error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeUnknown _ ->
                viewResumeUnknown

            _ ->
                text ""

    else
        case status of
            ResumeIdle ->
                div [ class "actions" ]
                    [ button [ class "secondary", onClick ResumeTask ] [ text "Resume task" ]
                    , p [ class "hint" ] [ text "Continue without additional instructions." ]
                    ]

            ResumeConfirming ->
                div [ class "actions" ]
                    [ span [] [ text "Resume this finished task?" ]
                    , button [ onClick ConfirmResume ] [ text "Resume" ]
                    , button [ class "secondary", onClick DismissResume ] [ text "Keep finished" ]
                    ]

            ResumePending _ ->
                p [ class "hint" ] [ text "Starting a new attempt..." ]

            ResumeFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeRetryable error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    , if model.refreshing then
                        text ""

                      else
                        button [ class "secondary", onClick ResumeTask ] [ text "Try again" ]
                    ]

            ResumeRequested attemptId ->
                p [ class "notice" ]
                    [ text ("Resume accepted for " ++ attemptId ++ ". Current state: " ++ detail.session.state) ]

            ResumeUnknown _ ->
                viewResumeUnknown


viewResumeUnknown : Html Msg
viewResumeUnknown =
    div [ class "error", attributeRole "alert" ]
        [ strong [] [ text "Resume outcome unknown" ]
        , p [] [ text "The request may have succeeded. Refresh the task before trying again." ]
        , button [ class "secondary", onClick RefreshSession ] [ text "Refresh task" ]
        ]


viewFiles : Model -> Api.SessionDetail -> Html Msg
viewFiles model detail =
    if fileDirty model && (detail.session.repository == Nothing || not (resumable detail.session.state) || model.workspaceStatus /= WorkspaceReady || not (fileEditable model)) then
        viewDraftRecovery model detail

    else if detail.session.repository == Nothing then
        p [ class "hint" ] [ text "Direct editing is available only for tasks with a repository workspace." ]

    else if not (resumable detail.session.state) then
        p [ class "hint" ] [ text "Files can be edited after the task finishes." ]

    else
        case model.workspaceStatus of
            WorkspaceIdle ->
                button [ class "secondary", onClick LoadWorkspace ] [ text "Load files" ]

            WorkspaceLoading ->
                p [ class "hint" ] [ text "Loading files..." ]

            WorkspaceFailed error ->
                div []
                    [ div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot load files" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]
                    , button [ class "secondary", onClick LoadWorkspace ] [ text "Try again" ]
                    ]

            WorkspaceReady ->
                div [ class "files-pane" ]
                    [ div [ class "files-toolbar" ]
                        [ button [ class "secondary", onClick LoadWorkspace, disabled (fileDirty model) ] [ text "Refresh" ]
                        , if model.workspaceDir == "" then
                            text ""

                          else
                            button [ class "secondary", onClick (OpenWorkspaceDirectory (workspaceParent model.workspaceDir)), disabled (fileDirty model) ] [ text "Up" ]
                        , span [ class "files-dir" ] [ text (if model.workspaceDir == "" then "/" else "/" ++ model.workspaceDir) ]
                        ]
                    , if List.isEmpty model.workspaceEntries then
                        p [ class "hint" ] [ text "This directory is empty." ]

                      else
                        ul [ class "file-list" ] (List.map (viewWorkspaceEntry model) model.workspaceEntries)
                    , viewFileEditor model
                    ]


viewDraftRecovery : Model -> Api.SessionDetail -> Html Msg
viewDraftRecovery model detail =
    let
        terminal =
            resumable detail.session.state

        canReload =
            terminal && detail.session.repository /= Nothing

        loading =
            model.workspaceStatus == WorkspaceLoading || (case model.fileStatus of
                FileLoading _ ->
                    True

                _ ->
                    False
            )
    in
    div [ class "file-editor draft-recovery" ]
        [ div [ class "file-editor-heading" ]
            [ strong [] [ text (Maybe.withDefault "" model.selectedFilePath) ]
            , span [ class "file-dirty" ] [ text "unsaved draft" ]
            ]
        , p [ class "hint" ]
            [ text
                (if loading then
                    "Loading the workspace. Your draft is preserved; copy it or discard it."

                 else
                    case model.workspaceStatus of
                        WorkspaceFailed _ ->
                            if canReload then
                                "The workspace listing is unavailable. Your draft is preserved; copy it or load the files again."

                            else
                                "The workspace listing is unavailable. Your draft is preserved; copy it or discard it."

                        _ ->
                            if not terminal then
                                "The task is not editable right now. Your draft is preserved; copy it or discard it."

                            else
                                "The file is not editable right now. Your draft is preserved; copy it or discard it."
                )
            ]
        , case model.workspaceStatus of
            WorkspaceFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot load files" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            _ ->
                text ""
        , textarea
            [ id "file-draft-recovery"
            , rows 12
            , value model.fileContent
            , attribute "readonly" "readonly"
            , spellcheck False
            ]
            []
        , div [ class "actions" ]
            [ if canReload then
                button [ class "secondary", onClick LoadWorkspace, disabled loading ] [ text "Load files" ]

              else
                text ""
            , button [ class "danger", onClick DiscardFileDraft ] [ text "Discard draft" ]
            ]
        ]


viewWorkspaceEntry : Model -> Api.WorkspaceEntry -> Html Msg
viewWorkspaceEntry model entry =
    li []
        [ button
            [ class "file-entry"
            , type_ "button"
            , onClick
                (case entry.kind of
                    Api.WorkspaceDirectoryEntry ->
                        OpenWorkspaceDirectory entry.path

                    Api.WorkspaceFileEntry ->
                        LoadWorkspaceFile entry.path
                )
            , disabled (fileDirty model)
            ]
            [ span [ class "file-kind" ] [ text (if entry.kind == Api.WorkspaceDirectoryEntry then "dir" else "file") ]
            , span [ class "file-name" ] [ text entry.name ]
            ]
        ]


viewFileEditor : Model -> Html Msg
viewFileEditor model =
    case model.selectedFilePath of
        Nothing ->
            text ""

        Just path ->
            let
                editable =
                    fileEditable model

                loading =
                    case model.fileStatus of
                        FileLoading _ ->
                            True

                        _ ->
                            False

                statusLabel =
                    case model.fileStatus of
                        FileSaving _ ->
                            "saving"

                        FileSaveFailed _ ->
                            "save failed"

                        FileLoading _ ->
                            "loading"

                        FileLoadFailed _ ->
                            "load failed"

                        FileReady ->
                            if fileDirty model then
                                "unsaved changes; save or reload before switching"

                            else
                                "saved"

                        FileSaved ->
                            "saved"

                        FileIdle ->
                            "not loaded"
            in
            div [ class "file-editor" ]
                [ div [ class "file-editor-heading" ]
                    [ strong [] [ text path ]
                    , span [ class "file-dirty" ] [ text statusLabel ]
                    ]
                , case model.fileStatus of
                    FileLoading _ ->
                        p [ class "hint" ] [ text "Loading file..." ]

                    FileLoadFailed error ->
                        div [ class "error", attributeRole "alert" ]
                            [ strong [] [ text "Cannot load file" ]
                            , p [] [ text (Api.errorMessage error) ]
                            ]

                    FileSaveFailed error ->
                        div [ class "error", attributeRole "alert" ]
                            [ strong [] [ text "Cannot save file" ]
                            , p [] [ text (Api.errorMessage error) ]
                            ]

                    _ ->
                        text ""
                , if editable && hasMixedLineEndings model.fileBaseline then
                    p [ class "hint" ] [ text "This file has mixed line endings. Saving normalizes them to LF." ]

                  else
                    text ""
                , if editable then
                    textarea
                        [ id "file-editor"
                        , rows 20
                        , value model.fileContent
                        , onInput FileContentChanged
                        , disabled (fileSaving model)
                        , spellcheck False
                        ]
                        []

                  else
                    text ""
                , div [ class "actions" ]
                    [ button [ onClick SaveFile, disabled (not editable || not (fileDirty model) || fileSaving model) ] [ text (if fileSaving model then "Saving..." else "Save file") ]
                    , button [ class "secondary", onClick (LoadWorkspaceFile path), disabled (fileSaving model || loading) ] [ text (if fileDirty model then "Reload (discard changes)" else "Reload") ]
                    , if fileDirty model then
                        button [ class "secondary", onClick DiscardFileDraft, disabled (fileSaving model) ] [ text "Discard draft" ]

                      else
                        text ""
                    ]
                , case model.fileStatus of
                    FileSaved ->
                        p [ class "notice" ] [ text "File saved." ]

                    _ ->
                        text ""
                ]




workspaceParent : String -> String
workspaceParent path =
    let
        parts =
            String.split "/" path
    in
    String.join "/" (List.take (max 0 (List.length parts - 1)) parts)


viewInstructions : Model -> Api.SessionDetail -> Html Msg
viewInstructions model detail =
    let
        taskId =
            detail.session.taskId

        prompt =
            String.trim model.instructionDraft

        pending =
            instructionPending model taskId

        sendable =
            resumable detail.session.state
                && prompt /= ""
                && String.length prompt <= 131072
                && not (instructionBlocking model taskId)
                && not (resumePending model taskId)
                && model.cancelStatus /= CancelPending
                && not (fileDirty model)
    in
    div [ class "composer" ]
        ([ div [ class "composer-row additional-instructions" ]
            [ span [ class "composer-plus", attribute "aria-hidden" "true" ] [ text "+" ]
            , input
                [ id "additional-instruction"
                , type_ "text"
                , attribute "aria-describedby" "additional-instruction-reason"
                , value model.instructionDraft
                , onInput InstructionChanged
                , preventDefaultOn "keydown" promptShortcut
                , disabled (pending || not (resumable detail.session.state))
                , placeholder
                    (if resumable detail.session.state then
                        "Send follow-up"

                     else
                        "Task is still running"
                    )
                ]
                []
            , viewModelPicker model detail pending
            , button
                [ class "send-button"
                , type_ "button"
                , onClick SendInstruction
                , disabled (not sendable)
                , attribute "aria-label" "Send follow-up"
                , Html.Attributes.title "Send (⌘Enter)"
                ]
                [ text "↑" ]
            ]
         , p [ id "additional-instruction-reason", class "hint" ]
            [ text
                (if not (resumable detail.session.state) then
                    "Additional instructions are available after the task finishes."

                 else if fileDirty model then
                    "Save or reload the edited file before sending an instruction."

                 else
                    ""
                )
            ]
         ]
            ++ statusMessages model taskId
        )


viewModelPicker : Model -> Api.SessionDetail -> Bool -> Html Msg
viewModelPicker model detail pending =
    let
        name =
            modelDisplayName model
    in
    div [ class "model-picker" ]
        [ button
            [ id "model-trigger"
            , class "model-trigger"
            , type_ "button"
            , onClick ToggleModelMenu
            , disabled (pending || not (resumable detail.session.state))
            , attribute "aria-expanded"
                (if model.modelMenuOpen then
                    "true"

                 else
                    "false"
                )
            , attribute "aria-controls" "model-menu"
            , attribute "aria-label" ("Model: " ++ name)
            , Html.Attributes.title name
            ]
            [ span [ class "model-dot", attribute "aria-hidden" "true" ] []
            , span [ class "model-name" ] [ text name ]
            , span [ class "model-chevron", attribute "aria-hidden" "true" ] [ text "⌄" ]
            ]
        , if model.modelMenuOpen then
            div [ class "model-menu-backdrop", onClick CloseModelMenu ] []

          else
            text ""
        , if model.modelMenuOpen then
            viewModelMenu model

          else
            text ""
        ]


viewModelMenu : Model -> Html Msg
viewModelMenu model =
    let
        isDefault =
            String.trim model.instructionModel == ""
    in
    div
        [ id "model-menu"
        , class "model-menu"
        , attribute "role" "dialog"
        , attribute "aria-label" "Model"
        ]
        [ div [ class "model-menu-title" ] [ text "Model" ]
        , button
            [ class "model-option"
            , type_ "button"
            , onClick SelectDefaultModel
            ]
            [ span [ class "model-option-check" ] [ text (if isDefault then "✓" else "") ]
            , span [ class "model-option-name" ] [ text "Default model" ]
            , span [ class "model-option-note" ] [ text "No override" ]
            ]
        , div [ class "model-menu-divider" ] []
        , label [ for "model-draft" ] [ text "Custom model ID" ]
        , input
            [ id "model-draft"
            , type_ "text"
            , value model.modelDraft
            , onInput ModelDraftChanged
            , on "keydown" modelInputKey
            , placeholder "provider/model-id"
            , autocomplete False
            , spellcheck False
            ]
            []
        , div [ class "model-menu-actions" ]
            [ button [ type_ "button", onClick ApplyModel ] [ text "Apply" ] ]
        , p [ class "model-menu-hint" ] [ text "For the next local attempt." ]
        ]


promptShortcut : Decode.Decoder ( Msg, Bool )
promptShortcut =
    Decode.map6
        (\key meta ctrl composing keyCode repeated ->
            if not composing && keyCode /= 229 && not repeated && key == "Enter" && (meta || ctrl) then
                ( SendInstruction, True )

            else
                ( NoOp, False )
        )
        (Decode.field "key" Decode.string)
        (booleanField "metaKey")
        (booleanField "ctrlKey")
        (booleanField "isComposing")
        (intField "keyCode")
        (booleanField "repeat")


booleanField : String -> Decode.Decoder Bool
booleanField name =
    Decode.oneOf [ Decode.field name Decode.bool, Decode.succeed False ]


intField : String -> Decode.Decoder Int
intField name =
    Decode.oneOf [ Decode.field name Decode.int, Decode.succeed 0 ]


modelInputKey : Decode.Decoder Msg
modelInputKey =
    Decode.map4
        (\key composing keyCode repeated ->
            if composing || keyCode == 229 || repeated then
                NoOp

            else if key == "Enter" then
                ApplyModel

            else if key == "Escape" then
                DismissModelMenu

            else
                NoOp
        )
        (Decode.field "key" Decode.string)
        (booleanField "isComposing")
        (intField "keyCode")
        (booleanField "repeat")


modelDisplayName : Model -> String
modelDisplayName model =
    case optionalText model.instructionModel of
        Just name ->
            name

        Nothing ->
            "Default model"


statusMessages : Model -> String -> List (Html Msg)
statusMessages model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            [ p [ class "hint" ] [ text "Starting a new attempt..." ] ]

        InstructionFailed error ->
            [ div [ class "error", attributeRole "alert" ]
                [ strong [] [ text "Cannot send instruction" ]
                , p [] [ text (Api.errorMessage error) ]
                ]
            ]

        InstructionRequested attemptId ->
            [ p [ class "notice" ] [ text ("Instruction accepted for " ++ attemptId ++ ".") ] ]

        InstructionUnknown _ ->
            [ div [ class "error", attributeRole "alert" ]
                [ strong [] [ text "Instruction outcome unknown" ]
                , p [] [ text "The request may have succeeded. Refresh the task before trying again." ]
                , div [ class "actions" ]
                    [ button [ class "secondary", onClick RefreshSession ] [ text "Refresh task" ]
                    , button [ class "danger", onClick DismissInstructionUnknown ] [ text "Dismiss and allow resend" ]
                    ]
                ]
            ]

        InstructionIdle ->
            []


type ChatLogEvent
    = ChatLogAssistant String
    | ChatLogToolStart String String String
    | ChatLogToolEnd String String Bool String


type alias ChatBuild =
    { items : List ChatItem
    , toolResults : Dict.Dict String ( String, Bool, String )
    }


chatEntries : List Api.LogEntry -> List ChatItem
chatEntries logs =
    let
        built =
            List.foldl addChatEntry { items = [], toolResults = Dict.empty } logs
    in
    List.map (applyToolResults built.toolResults) (List.reverse built.items)


addChatEntry : Api.LogEntry -> ChatBuild -> ChatBuild
addChatEntry entry build =
    let
        item value =
            { chatTimestamp = entry.ts
            , chatSeq = entry.seq
            , chatEntry = value
            }
    in
    if entry.stream == "stderr" || entry.level == "error" then
        { build | items = item (ChatEvent (truncateChat 2000 entry.message)) :: build.items }

    else
        case decodeChatLogEvent entry.message of
            Just (ChatLogAssistant text) ->
                { build | items = item (ChatAssistant (truncateChat 20000 text)) :: build.items }

            Just (ChatLogToolStart toolId toolName detail) ->
                { build
                    | items =
                        item
                            (ChatTool
                                { toolId = toolId
                                , toolName = toolName
                                , toolDetail = detail
                                , toolResult = Nothing
                                , toolIsError = False
                                }
                            )
                            :: build.items
                }

            Just (ChatLogToolEnd toolId toolName isError result) ->
                { build
                    | toolResults =
                        Dict.insert toolId ( toolName, isError, truncateChat 6000 result ) build.toolResults
                }

            Nothing ->
                build


applyToolResults : Dict.Dict String ( String, Bool, String ) -> ChatItem -> ChatItem
applyToolResults results item =
    case item.chatEntry of
        ChatTool tool ->
            case Dict.get tool.toolId results of
                Just ( toolName, isError, result ) ->
                    { item
                        | chatEntry =
                            ChatTool
                                { tool
                                    | toolName =
                                        if tool.toolName == "" then
                                            toolName

                                        else
                                            tool.toolName
                                    , toolResult = Just result
                                    , toolIsError = isError
                                }
                    }

                Nothing ->
                    item

        _ ->
            item


decodeChatLogEvent : String -> Maybe ChatLogEvent
decodeChatLogEvent raw =
    Decode.decodeString chatLogEventDecoder raw
        |> Result.toMaybe


chatLogEventDecoder : Decode.Decoder ChatLogEvent
chatLogEventDecoder =
    Decode.oneOf
        [ assistantMessageDecoder
        , toolStartDecoder
        , toolEndDecoder
        ]


assistantMessageDecoder : Decode.Decoder ChatLogEvent
assistantMessageDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "message_end" then
                    Decode.field "message"
                        (Decode.map2 Tuple.pair
                            (Decode.field "role" Decode.string)
                            (Decode.field "content" (Decode.list (Decode.maybe chatTextPartDecoder)))
                        )
                        |> Decode.andThen
                            (\( role, parts ) ->
                                let
                                    text =
                                        String.join "\n" (List.filterMap identity parts)
                                in
                                if role == "assistant" && text /= "" then
                                    Decode.succeed (ChatLogAssistant text)

                                else
                                    Decode.fail "not an assistant text message"
                            )

                else
                    Decode.fail "not a message end"
            )


chatTextPartDecoder : Decode.Decoder String
chatTextPartDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "text" then
                    Decode.field "text" Decode.string

                else
                    Decode.fail "not a text part"
            )


toolStartDecoder : Decode.Decoder ChatLogEvent
toolStartDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "tool_execution_start" then
                    Decode.map3
                        (\toolId toolName args -> ChatLogToolStart toolId toolName (toolSummary toolName args))
                        (Decode.field "toolCallId" Decode.string)
                        (Decode.field "toolName" Decode.string)
                        (Decode.field "args" Decode.value)

                else
                    Decode.fail "not a tool start"
            )


toolEndDecoder : Decode.Decoder ChatLogEvent
toolEndDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "tool_execution_end" then
                    Decode.map4
                        (\toolId toolName isError result -> ChatLogToolEnd toolId toolName isError result)
                        (Decode.field "toolCallId" Decode.string)
                        (Decode.field "toolName" Decode.string)
                        (Decode.field "isError" Decode.bool)
                        (Decode.field "result" toolResultDecoder)

                else
                    Decode.fail "not a tool end"
            )


toolResultDecoder : Decode.Decoder String
toolResultDecoder =
    let
        structured =
            Decode.field "structuredContent" (Decode.field "output" Decode.string)
    in
    Decode.oneOf
        [ Decode.field "content" (Decode.list (Decode.maybe chatTextPartDecoder))
            |> Decode.map (String.join "\n" << List.filterMap identity)
            |> Decode.andThen
                (\contentText ->
                    if String.trim contentText == "" then
                        structured

                    else
                        Decode.succeed contentText
                )
        , structured
        , Decode.succeed ""
        ]


toolSummary : String -> Decode.Value -> String
toolSummary toolName args =
    case Decode.decodeValue (Decode.field "command" Decode.string) args of
        Ok command ->
            truncateChat 220 (firstLine command)

        Err _ ->
            truncateChat 220 (Encode.encode 0 args)


firstLine : String -> String
firstLine text =
    String.split "\n" text
        |> List.head
        |> Maybe.withDefault text


truncateChat : Int -> String -> String
truncateChat limit text =
    if String.length text > limit then
        String.left limit text ++ "…"

    else
        text


conversationItems : Api.SessionDetail -> List Api.LogEntry -> List ConversationItem
conversationItems detail logs =
    let
        boundaries =
            attemptBoundaries detail

        chat =
            List.map ConversationChat (chatEntries logs)

        attempts =
            List.indexedMap (conversationAttempt detail boundaries) detail.attempts
                |> List.concat

        keyed =
            List.map (\item -> ( conversationSortKey boundaries item, item )) (chat ++ attempts)
    in
    List.map Tuple.second (List.sortBy Tuple.first keyed)


attemptBoundaries : Api.SessionDetail -> List ( Int, String )
attemptBoundaries detail =
    List.indexedMap
        (\index attempt ->
            ( index + 1
            , normalizeSortTimestamp (attemptStartTimestamp detail index attempt)
            )
        )
        detail.attempts


conversationSortKey : List ( Int, String ) -> ConversationItem -> ( String, Int, Int )
conversationSortKey boundaries item =
    case item of
        ConversationChat chatItem ->
            ( normalizeSortTimestamp chatItem.chatTimestamp
            , chatAttemptNumber boundaries chatItem.chatTimestamp * 4 + 1
            , chatItem.chatSeq
            )

        ConversationUser number timestamp _ ->
            ( normalizeSortTimestamp timestamp, number * 4, 0 )

        ConversationResume number timestamp ->
            ( normalizeSortTimestamp timestamp, number * 4, 0 )

        ConversationRun number attempt _ ->
            ( normalizeSortTimestamp (Maybe.withDefault "9999-12-31T23:59:59Z" attempt.finishedAt), number * 4 + 2, 0 )


chatAttemptNumber : List ( Int, String ) -> String -> Int
chatAttemptNumber boundaries timestamp =
    let
        normalized =
            normalizeSortTimestamp timestamp
    in
    List.foldl
        (\(number, startTs) best ->
            if startTs <= normalized && number > best then
                number

            else
                best
        )
        0
        boundaries


attemptStartTimestamp : Api.SessionDetail -> Int -> Api.Attempt -> String
attemptStartTimestamp detail index attempt =
    if index == 0 then
        detail.session.createdAt

    else
        case attempt.startedAt of
            Just timestamp ->
                timestamp

            Nothing ->
                detail.attempts
                    |> List.take index
                    |> List.reverse
                    |> List.filterMap
                        (\previous ->
                            case previous.finishedAt of
                                Just timestamp ->
                                    Just timestamp

                                Nothing ->
                                    previous.startedAt
                        )
                    |> List.head
                    |> Maybe.withDefault detail.session.createdAt


conversationAttempt : Api.SessionDetail -> List ( Int, String ) -> Int -> Api.Attempt -> List ConversationItem
conversationAttempt detail boundaries index attempt =
    let
        number =
            index + 1

        promptTs =
            case List.head (List.drop index boundaries) of
                Just ( _, timestamp ) ->
                    timestamp

                Nothing ->
                    detail.session.createdAt

        promptText =
            if index == 0 then
                detail.session.prompt

            else
                Maybe.withDefault "Instruction not recorded" attempt.prompt

        isResume =
            attempt.prompt == Just resumePromptText

        userItems =
            if isResume then
                [ ConversationResume number promptTs ]

            else
                [ ConversationUser number promptTs promptText ]
    in
    userItems
        ++ [ ConversationRun number attempt (index == List.length detail.attempts - 1) ]
normalizeSortTimestamp : String -> String
normalizeSortTimestamp timestamp =
    Maybe.withDefault timestamp (normalizeTimestamp timestamp)


viewConversation : Maybe Time.Zone -> Api.SessionDetail -> List Api.LogEntry -> Html Msg
viewConversation maybeZone detail logs =
    div [ class "conversation-thread" ]
        (List.map (viewConversationItem maybeZone detail) (conversationItems detail logs))


viewConversationItem : Maybe Time.Zone -> Api.SessionDetail -> ConversationItem -> Html Msg
viewConversationItem maybeZone detail item =
    case item of
        ConversationUser _ timestamp body ->
            div [ class "chat-message user-message" ]
                [ span [ class "chat-message-label", Html.Attributes.title timestamp ] [ text ("You · " ++ displayCompactTimestamp maybeZone timestamp) ]
                , div [ class "chat-message-body" ] [ text body ]
                ]

        ConversationResume _ timestamp ->
            div [ class "timeline-event" ]
                [ span [ class "timeline-label", Html.Attributes.title timestamp ] [ text ("Resume · " ++ displayCompactTimestamp maybeZone timestamp) ]
                , span [] [ text "Continuation requested for this task." ]
                ]

        ConversationChat chatItem ->
            viewChatEntry maybeZone chatItem

        ConversationRun number attempt current ->
            viewRunCard maybeZone detail current number attempt


viewChat : Model -> String -> Html Msg
viewChat model taskId =
    if model.logsTaskId /= Just taskId then
        button [ class "secondary", onClick LoadLogs ] [ text "Load conversation" ]

    else
        case model.logsStatus of
            LogsLoading append ->
                if append && not (List.isEmpty model.logs) then
                    div [ class "chat-thread" ]
                        (List.map (viewChatEntry model.timeZone) (chatEntries model.logs))

                else
                    p [ class "hint" ] [ text "Loading conversation..." ]

            LogsFailed error ->
                div []
                    [ div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot load conversation" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]
                    , button [ class "secondary", onClick LoadLogs ] [ text "Try again" ]
                    ]

            _ ->
                let
                    entries =
                        chatEntries model.logs
                in
                if List.isEmpty entries then
                    p [ class "hint" ] [ text "No assistant messages were found in the loaded logs." ]

                else
                    div [ class "chat-thread" ] (List.map (viewChatEntry model.timeZone) entries)


viewChatEntry : Maybe Time.Zone -> ChatItem -> Html Msg
viewChatEntry maybeZone item =
    case item.chatEntry of
        ChatAssistant messageText ->
            div [ class "chat-message assistant-message" ]
                [ span [ class "chat-message-label", Html.Attributes.title item.chatTimestamp ] [ text ("Assistant · " ++ displayCompactTimestamp maybeZone item.chatTimestamp) ]
                , div [ class "chat-message-body" ] [ text messageText ]
                ]

        ChatTool tool ->
            div [ class "chat-tool" ]
                [ div [ class "chat-tool-heading" ]
                    [ span [ class "chat-tool-label", Html.Attributes.title item.chatTimestamp ] [ text ("Tool · " ++ displayCompactTimestamp maybeZone item.chatTimestamp) ]
                    , strong [] [ text tool.toolName ]
                    , if tool.toolDetail == "" then
                        text ""

                      else
                        span [ class "chat-tool-detail" ] [ text tool.toolDetail ]
                    ]
                , case tool.toolResult of
                    Nothing ->
                        text ""

                    Just result ->
                        details
                            [ class "chat-tool-result"
                            , on "toggle" (Decode.succeed ConversationLayoutChanged)
                            ]
                            [ summary [] [ text (if tool.toolIsError then "Error output" else "Output") ]
                            , div [ class "chat-tool-output" ] [ text result ]
                            ]
                ]

        ChatEvent eventText ->
            div [ class "chat-event" ] [ text eventText ]


viewLogs : Model -> String -> Html Msg
viewLogs model taskId =
    if model.logsTaskId /= Just taskId then
        button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]

    else
        case model.logsStatus of
            LogsLoading append ->
                if append && not (List.isEmpty model.logs) then
                    div [ class "logs" ]
                        [ viewLogEntries model.timeZone (recentLogEntries model.logs)
                        , p [ class "hint" ] [ text "Loading newer logs..." ]
                        ]

                else
                    p [ class "hint" ] [ text "Loading logs..." ]

            LogsFailed error ->
                div [ class "logs" ]
                    [ div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot load logs" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]
                    , button [ class "secondary", onClick LoadLogs ] [ text "Reload logs" ]
                    ]

            LogsIdle ->
                button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]

            LogsReady ->
                div [ class "logs" ]
                    [ if List.isEmpty model.logs then
                        p [ class "hint" ] [ text "No log entries." ]

                      else
                        viewLogEntries model.timeZone (recentLogEntries model.logs)
                    , button [ class "secondary", onClick LoadNewerLogs ] [ text "Load newer logs" ]
                    ]


recentLogEntries : List Api.LogEntry -> List Api.LogEntry
recentLogEntries entries =
    let
        count =
            List.length entries
    in
    List.drop (max 0 (count - 200)) entries


viewLogEntries : Maybe Time.Zone -> List Api.LogEntry -> Html Msg
viewLogEntries maybeZone entries =
    ul [ class "log-list" ] (List.map (viewLogEntry maybeZone) entries)


viewLogEntry : Maybe Time.Zone -> Api.LogEntry -> Html Msg
viewLogEntry maybeZone entry =
    li [ class "log-entry" ]
        [ span [ class "log-meta" ]
            [ text ("#" ++ String.fromInt entry.seq ++ " ")
            , timeElement maybeZone entry.ts
            , text (" " ++ entry.stream ++ " " ++ entry.level)
            ]
        , span [ class "log-message" ] [ text entry.message ]
        ]


viewAttempts : Maybe Time.Zone -> List Api.Attempt -> Html Msg
viewAttempts maybeZone attempts =
    let
        lastIndex =
            List.length attempts - 1
    in
    if List.isEmpty attempts then
        p [ class "hint" ] [ text "No attempts recorded." ]

    else
        ul [ class "attempts" ] <|
            List.indexedMap
                (\index attempt ->
                    let
                        current =
                            index == lastIndex
                    in
                    li [ class ("attempt" ++ (if current then " current" else "")) ]
                        [ div [ class "attempt-heading" ]
                            [ strong [] [ text attempt.attemptId ]
                            , span [ class "state" ] [ text attempt.state ]
                            , if current then
                                span [ class "current-badge" ] [ text "current" ]

                              else
                                text ""
                            ]
                        , case attempt.prompt of
                            Just prompt ->
                                p [ class "attempt-prompt" ] [ text prompt ]

                            Nothing ->
                                text ""
                        , p [ class "attempt-step" ]
                            [ text ("step: " ++ Maybe.withDefault "not reported" attempt.step) ]
                        , p [ class "attempt-times" ]
                            [ text "started: "
                            , optionalTimeElement maybeZone "not started" attempt.startedAt
                            , text " / finished: "
                            , optionalTimeElement maybeZone "not finished" attempt.finishedAt
                            ]
                        ]
                )
                attempts


definition : String -> String -> Html Msg
definition term value =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [] [ text value ]
        ]


definitionTimestamp : Maybe Time.Zone -> String -> String -> Html Msg
definitionTimestamp maybeZone term timestamp =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [] [ timeElement maybeZone timestamp ]
        ]


definitionPreformatted : String -> String -> Html Msg
definitionPreformatted term value =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [ class "preformatted" ] [ text value ]
        ]


attributeRole : String -> Html.Attribute msg
attributeRole role =
    Html.Attributes.attribute "role" role


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Time.every 5000 (\_ -> Poll)
        , Browser.Events.onResize (\width _ -> GotViewport width)
        , Browser.Events.onKeyDown (Decode.map KeyDown (Decode.field "key" Decode.string))
        , conversationScrolled (\_ -> ConversationScrolled)
        ]


document : Model -> Browser.Document Msg
document model =
    { title =
        case model.status of
            Loaded detail ->
                detail.session.taskId ++ " · home-agents"

            _ ->
                "home-agents"
    , body = [ view model ]
    }


main : Program () Model Msg
main =
    Browser.application
        { init = initApp
        , update = update
        , view = document
        , subscriptions = subscriptions
        , onUrlChange = UrlChanged
        , onUrlRequest = UrlRequested
        }
