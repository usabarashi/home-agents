module Main.Navigation exposing (..)

import Api
import Browser.Navigation as Nav
import Main.State exposing (resetDetailScroll)
import Main.State.File exposing (fileDirty)
import Main.State.Session exposing (instructionInFlight, selectedTaskId)
import Main.Types exposing (..)
import Url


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
        , instructionAttachments = []
        , instructionAttachmentsPending = False
        , instructionAttachmentRequest = model.instructionAttachmentRequest + 1
        , instructionModel = ""
        , modelMenuOpen = False
        , modelDraft = ""
        , instructionStatus = InstructionIdle
        , instructionTaskId = Nothing
        , attachmentPreview = Nothing
        , attachmentPreviewReturnFocus = Nothing
        , workspaceEntries = []
        , workspaceStatus = WorkspaceIdle
        , workspaceTaskId = Nothing
        , selectedFilePath = Nothing
        , fileContent = ""
        , fileBaseline = ""
        , fileStatus = FileIdle
        , refreshError = Nothing
    }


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
        , instructionAttachments = []
        , instructionAttachmentsPending = False
        , instructionAttachmentRequest = model.instructionAttachmentRequest + 1
        , instructionModel = ""
        , modelMenuOpen = False
        , modelDraft = ""
        , instructionStatus = InstructionIdle
        , instructionRequest = model.instructionRequest + 1
        , instructionTaskId = Nothing
        , attachmentPreview = Nothing
        , attachmentPreviewReturnFocus = Nothing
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


