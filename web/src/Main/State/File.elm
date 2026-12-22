module Main.State.File exposing (..)

import Api
import Dict
import Main.State.FileText exposing (..)
import Main.State.Session exposing (selectedTaskId)
import Main.Types exposing (..)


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


applySaveFileResult : Model -> Int -> Result Api.Error Api.SaveFile -> ( Model, Cmd Msg )
applySaveFileResult model requestId result =
    case model.fileStatus of
        FileSaving snapshot ->
            if requestId /= model.fileRequest then
                ( model, Cmd.none )

            else
                applySaveResult model snapshot result

        _ ->
            ( model, Cmd.none )


applySaveResult : Model -> String -> Result Api.Error Api.SaveFile -> ( Model, Cmd Msg )
applySaveResult model snapshot result =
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


