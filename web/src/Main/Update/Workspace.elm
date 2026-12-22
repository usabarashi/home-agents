module Main.Update.Workspace exposing (update)

import Api
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.State.FileText exposing (..)
import Main.Types exposing (..)

startWorkspaceLoad : Model -> Api.SessionDetail -> ( Model, Cmd Msg )
startWorkspaceLoad model detail =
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


startWorkspaceFileLoad : Model -> String -> String -> ( Model, Cmd Msg )
startWorkspaceFileLoad model taskId path =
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


update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        LoadWorkspace ->
            Just <|
                case model.status of
                    Loaded detail ->
                        case detail.session.repository of
                            Nothing ->
                                ( model, Cmd.none )

                            Just _ ->
                                startWorkspaceLoad model detail

                    _ ->
                        ( model, Cmd.none )

        GotWorkspace requestId taskId result ->
            Just <|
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
            Just <|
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
            Just <|
                if fileDirty model && model.selectedFilePath /= Just path then
                    ( model, Cmd.none )

                else
                    case model.status of
                        Loaded detail ->
                            startWorkspaceFileLoad model detail.session.taskId path

                        _ ->
                            ( model, Cmd.none )

        GotWorkspaceFile requestId taskId path result ->
            Just <|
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
            Just <|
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
            Just <|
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
            Just <|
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
            Just <|
                if model.workspaceTaskId /= Just taskId then
                    ( model, Cmd.none )

                else
                    applySaveFileResult model requestId result

        _ ->
            Nothing


