port module Main exposing (init, main, update)

import Api
import Main.Types exposing (..)
import Main.Navigation exposing (..)
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Update.Create as Create
import Main.Update.Instruction as Instruction
import Main.Update.Logs as Logs
import Main.Update.Resume as Resume
import Main.Update.Session as Session
import Main.Update.Workspace as Workspace
import Main.View exposing (..)
import Main.View.Attachments exposing (closeAttachmentPreview)
import Browser
import Browser.Dom
import Browser.Navigation as Nav
import Browser.Events
import Chat exposing (ChatEntry(..), ChatItem, ConversationItem(..), chatEntries, conversationItems, resumePromptText)
import Sessions exposing (mergePolledSessions, mergeRows, sortSessions, syncSummary)
import Dict
import Json.Decode as Decode
import Json.Encode as Encode
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Html.Lazy as Lazy
import Platform.Sub as Sub
import Task
import TimeFormat
import Time
import Url


port conversationScrolled : (Int -> msg) -> Sub msg


port setUnfinishedTaskCount : Int -> Cmd msg


port attachmentsSelected : (Decode.Value -> msg) -> Sub msg


port attachmentsPending : (Decode.Value -> msg) -> Sub msg


init : () -> ( Model, Cmd Msg )
init _ =
    ( { input = ""
      , status = Idle
      , nextRequest = 0
      , sessions = []
      , unfinishedCount = 0
      , nextCursor = Nothing
      , sessionsStatus = SessionsLoading False
      , sessionsRequest = 1
      , pollRequest = 0
      , pollInFlight = False
      , pollFailures = 0
      , pollSkip = 0
      , detailPollFailures = 0
      , detailPollSkip = 0
      , logsPollFailures = 0
      , logsPollSkip = 0
      , pageVisible = True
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
      , instructionAttachments = []
      , instructionAttachmentsPending = False
      , instructionAttachmentRequest = 0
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
      , createAttachments = []
      , createAttachmentsPending = False
      , createAttachmentRequest = 0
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
      , attachmentPreview = Nothing
      , attachmentPreviewReturnFocus = Nothing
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


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( nextModel, command ) =
            updateMessage msg model
    in
    ( nextModel
    , Cmd.batch [ command, setUnfinishedTaskCount nextModel.unfinishedCount ]
    )


updateMessage : Msg -> Model -> ( Model, Cmd Msg )
updateMessage msg model =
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

        ToggleSidebar ->
            if model.isMobile then
                ( { model | mobileSidebarOpen = not model.mobileSidebarOpen }, Cmd.none )

            else
                ( { model | sidebarCollapsed = not model.sidebarCollapsed }, Cmd.none )

        CloseMobileSidebar ->
            ( { model | mobileSidebarOpen = False }, focusSidebarToggle )

        KeyDown key ->
            if key == "Escape" && model.attachmentPreview /= Nothing then
                closeAttachmentPreview model

            else if key == "Escape" && model.modelMenuOpen then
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
                ( { model | createOpen = False, recentOpen = True, lookupOpen = False, createStatus = CreateIdle }
                , Cmd.batch [ resetDetailScroll, focusRecentTasks, navigateHome model ]
                )

        ShowLookup ->
            if model.createStatus == CreatePending || fileDirty model || instructionInFlight model then
                ( model, Cmd.none )

            else
                ( { model | createOpen = False, recentOpen = False, lookupOpen = True }
                , Cmd.batch [ resetDetailScroll, focusLookup, navigateHome model ]
                )

        _ ->
            dispatchDomainUpdate msg model


dispatchDomainUpdate : Msg -> Model -> ( Model, Cmd Msg )
dispatchDomainUpdate msg model =
    case Create.update msg model of
        Just result ->
            result

        Nothing ->
            case Session.update msg model of
                Just result ->
                    result

                Nothing ->
                    case Logs.update msg model of
                        Just result ->
                            result

                        Nothing ->
                            case Resume.update msg model of
                                Just result ->
                                    result

                                Nothing ->
                                    case Instruction.update msg model of
                                        Just result ->
                                            result

                                        Nothing ->
                                            case Workspace.update msg model of
                                                Just result ->
                                                    result

                                                Nothing ->
                                                    ( model, Cmd.none )

subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Time.every 5000 (\_ -> Poll)
        , Browser.Events.onVisibilityChange VisibilityChanged
        , Browser.Events.onResize (\width _ -> GotViewport width)
        , Browser.Events.onKeyDown (Decode.map KeyDown (Decode.field "key" Decode.string))
        , conversationScrolled (\_ -> ConversationScrolled)
        , attachmentsSelected AttachmentsSelected
        , attachmentsPending AttachmentsPending
        ]


document : Model -> Browser.Document Msg
document model =
    { title =
        case model.status of
            Loaded detail ->
                detail.session.taskId ++ " · Home Agents"

            _ ->
                "Home Agents"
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
