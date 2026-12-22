module Main.View.Workspace exposing (..)

import Api
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.State.FileText exposing (..)
import Main.Types exposing (..)
import Main.View.Format exposing (..)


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


