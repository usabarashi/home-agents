module Main.View exposing (..)

import Api
import Browser
import Browser.Dom
import Chat exposing (ChatEntry(..), ChatItem, ConversationItem(..), chatEntries, conversationItems, resumePromptText)
import Dict
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Html.Lazy as Lazy
import Json.Decode as Decode
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Types exposing (..)
import Main.View.Attachments exposing (..)
import Main.View.Chat exposing (..)
import Main.View.Create exposing (..)
import Main.View.Format exposing (..)
import Main.View.RunCard exposing (..)
import Main.View.Session exposing (..)
import Main.View.Workspace exposing (..)
import Sessions exposing (..)
import Task
import Time
import TimeFormat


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
        [ div ([ class pageClass ] ++ (if model.attachmentPreview /= Nothing then [ attribute "inert" "" ] else []))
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
                        [ h1 [] [ text "Home Agents" ] ]
                    ]
                , div [ class "sidebar-content" ]
                    [ nav [ class "sidebar-nav", attribute "aria-label" "Task navigation" ]
                        [ navItem model "new-task" "＋" "New task" model.createOpen OpenCreate
                        , navItem model "recent-tasks" "☷" "Tasks" model.recentOpen ShowRecentTasks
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
        , viewAttachmentPreviewModal model.attachmentPreview
        ]


viewTopbar : Model -> Html Msg
viewTopbar model =
    let
        sidebarOpen =
            if model.isMobile then
                model.mobileSidebarOpen

            else
                not model.sidebarCollapsed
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
            [ id "topbar-lookup"
            , class "icon-button"
            , type_ "button"
            , onClick ShowLookup
            , disabled (fileDirty model)
            , attribute "aria-label" "Search tasks"
            , Html.Attributes.title "Search tasks"
            ]
            [ span [ attribute "aria-hidden" "true" ] [ text "⌕" ] ]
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
            List.take 4 (sortSessions model.sessions)
    in
    section [ class "sidebar-preview" ]
        [ h2 [] [ text "Recent" ]
        , if List.isEmpty visible then
            p [ class "hint" ] [ text "No tasks yet." ]

          else
            ul [ class "preview-list" ] (List.map (viewPreviewItem model) visible)
        ]


viewPreviewItem : Model -> Api.SessionSummary -> Html Msg
viewPreviewItem model summary =
    let
        isCurrent =
            not (model.createOpen || model.recentOpen || model.lookupOpen)
                && (case model.status of
                        Loaded detail ->
                            detail.session.taskId == summary.taskId

                        _ ->
                            False
                   )
    in
    li []
        [ button
            [ class
                ("preview-item"
                    ++ (if isCurrent then
                            " active"

                        else
                            ""
                       )
                )
            , type_ "button"
            , onClick (SelectSession summary.taskId)
            , disabled (fileDirty model)
            , attribute "aria-current"
                (if isCurrent then
                    "true"

                 else
                    "false"
                )
            , Html.Attributes.title summary.updatedAt
            ]
            [ span
                [ class "preview-state"
                , attribute "role" "img"
                , Html.Attributes.title (stateLabel summary.state)
                , attribute "aria-label" (stateLabel summary.state)
                ]
                [ span [ class ("task-state-dot " ++ stateClass summary.state) ] [] ]
            , span [ class "preview-title" ] [ text summary.promptExcerpt ]
            , span [ class "preview-time" ] [ text (displayCompactTimestamp model.timeZone summary.updatedAt) ]
            ]
        ]


viewLookup : Model -> Html Msg
viewLookup model =
    section [ class "lookup-pane" ]
        [ h2 [] [ text "Search tasks" ]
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

viewSessions : Model -> Html Msg
viewSessions model =
    let
        visible =
            sortSessions model.sessions

        countLabel =
            if List.length visible == 1 then
                "1 task"

            else
                String.fromInt (List.length visible) ++ " tasks"
    in
    section [ id "recent-tasks-heading", class "sessions", attribute "aria-label" "Tasks", attribute "tabindex" "-1" ]
        [ div [ class "sessions-header" ]
            [ div [ class "sessions-title" ]
                [ p [ class "sessions-subtitle" ] [ text countLabel ]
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

