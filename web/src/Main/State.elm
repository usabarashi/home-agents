module Main.State exposing (..)

import Browser.Dom
import Main.Types exposing (..)
import Task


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
