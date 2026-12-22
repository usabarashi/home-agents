module MainTest exposing (suite)

import Api
import Browser.Events
import Dict
import Expect
import Html.Attributes as Attributes
import Json.Encode as Encode
import Main
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import Url


sampleSession : Api.SessionInfo
sampleSession =
    { taskId = "task-example"
    , createdAt = "2026-01-01T00:00:00Z"
    , updatedAt = "2026-01-01T00:01:00Z"
    , state = "succeeded"
    , prompt = "do the work"
    , repository = Nothing
    , client = { label = "test-client" }
    }


sampleAttempt : String -> Api.Attempt
sampleAttempt attemptId =
    { attemptId = attemptId
    , state = "succeeded"
    , step = Nothing
    , prompt = Nothing
    , startedAt = Just "2026-01-01T00:00:00Z"
    , finishedAt = Just "2026-01-01T00:00:30Z"
    , attachments = []
    }


sampleLog : Int -> String -> Api.LogEntry
sampleLog seq message =
    { seq = seq
    , ts = "2026-01-01T00:00:00Z"
    , stream = "runner"
    , level = "info"
    , message = message
    }


sampleLogsPage : List Api.LogEntry -> String -> Api.LogsPage
sampleLogsPage entries nextCursor =
    { entries = entries
    , nextCursor = nextCursor
    }


samplePage : List Api.SessionSummary -> Maybe String -> Api.SessionsPage
samplePage items nextCursor =
    { items = items
    , nextCursor = nextCursor
    , unfinishedCount = sampleUnfinishedCount items
    }


sampleUnfinishedCount : List Api.SessionSummary -> Int
sampleUnfinishedCount items =
    List.length
        (List.filter
            (\item ->
                item.state == "queued" || item.state == "starting" || item.state == "running" || item.state == "cancelling"
            )
            items
        )


runningDetail : Api.SessionDetail
runningDetail =
    { sampleDetail
        | session = { sampleSession | state = "running" }
        , attempts =
            [ { attemptId = "attempt-one"
              , state = "running"
              , step = Just "running tests"
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:00:00Z"
              , finishedAt = Nothing
              , attachments = []
              }
            ]
    }


completedRunningAttempt : Api.SessionDetail
completedRunningAttempt =
    { runningDetail
        | session = { sampleSession | state = "succeeded" }
        , attempts =
            [ { attemptId = "attempt-one"
              , state = "succeeded"
              , step = Nothing
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:00:00Z"
              , finishedAt = Just "2026-01-01T00:00:30Z"
              , attachments = []
              }
            ]
    }


cancelledAttemptDetail : Api.SessionDetail
cancelledAttemptDetail =
    { runningDetail
        | session = { sampleSession | state = "cancelled" }
        , attempts =
            [ { attemptId = "attempt-one"
              , state = "cancelled"
              , step = Nothing
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:00:00Z"
              , finishedAt = Just "2026-01-01T00:01:00Z"
              , attachments = []
              }
            ]
    }


resumeAcknowledgement : Api.ResumeTask
resumeAcknowledgement =
    { taskId = "task-example"
    , attemptId = "attempt-three"
    , state = "queued"
    }


resumedThree : Api.SessionDetail
resumedThree =
    { sampleDetail
        | session = { sampleSession | state = "running" }
        , attempts =
            [ sampleAttempt "attempt-one"
            , sampleAttempt "attempt-two"
            , { attemptId = "attempt-three"
              , state = "running"
              , step = Nothing
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:02:00Z"
              , finishedAt = Nothing
              , attachments = []
              }
            ]
    }


resumedAttempt : Api.SessionDetail
resumedAttempt =
    { runningDetail
        | attempts =
            [ { attemptId = "attempt-one"
              , state = "cancelled"
              , step = Nothing
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:00:00Z"
              , finishedAt = Just "2026-01-01T00:01:00Z"
              , attachments = []
              }
            , { attemptId = "attempt-two"
              , state = "running"
              , step = Nothing
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:02:00Z"
              , finishedAt = Nothing
              , attachments = []
              }
            ]
    }


stepDetail : Api.SessionDetail
stepDetail =
    { sampleDetail
        | attempts =
            [ sampleAttempt "attempt-one"
            , { attemptId = "attempt-two"
              , state = "running"
              , step = Just "running tests"
              , prompt = Nothing
              , startedAt = Just "2026-01-01T00:02:00Z"
              , finishedAt = Nothing
              , attachments = []
              }
            ]
    }


cancelAcknowledgement : Api.CancelTask
cancelAcknowledgement =
    { taskId = "task-example"
    , attemptId = "attempt-one"
    , state = "cancelling"
    }


sampleDetail : Api.SessionDetail
sampleDetail =
    { session = sampleSession
    , attempts = [ sampleAttempt "attempt-one", sampleAttempt "attempt-two" ]
    , changedFiles = []
    , logCursor = "0"
    }


pollSummary : String -> String -> String -> Api.SessionSummary
pollSummary taskId updatedAt state =
    { taskId = taskId
    , createdAt = "2026-01-01T00:00:00Z"
    , updatedAt = updatedAt
    , state = state
    , promptExcerpt = taskId
    , repository = Nothing
    , client = { label = "web" }
    }


modelForPoll : Main.Model
modelForPoll =
    let
        base =
            modelWith sampleDetail
    in
    { base
        | sessions =
            [ pollSummary "task-a" "2026-01-01T00:00:00Z" "queued"
            , pollSummary "task-b" "2026-01-01T00:00:00Z" "queued"
            ]
        , nextCursor = Just "next"
        , pollRequest = 3
        , pollInFlight = False
    }



modelWith : Api.SessionDetail -> Main.Model
modelWith detail =
    { input = detail.session.taskId
    , status = Main.Loaded detail
    , nextRequest = 0
    , sessions = []
    , unfinishedCount = 0
    , nextCursor = Nothing
    , sessionsStatus = Main.SessionsReady
    , sessionsRequest = 0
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
    , logsStatus = Main.LogsIdle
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
    , cancelStatus = Main.CancelIdle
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
    , instructionStatus = Main.InstructionIdle
    , instructionRequest = 0
    , instructionTaskId = Nothing
    , workspaceEntries = []
    , workspaceStatus = Main.WorkspaceIdle
    , workspaceRequest = 0
    , workspaceTaskId = Nothing
    , workspaceDir = ""
    , selectedFilePath = Nothing
    , fileContent = ""
    , fileBaseline = ""
    , fileStatus = Main.FileIdle
    , fileRequest = 0
    , createPrompt = ""
    , createAttachments = []
    , createAttachmentsPending = False
    , attachmentPreview = Nothing
    , attachmentPreviewReturnFocus = Nothing
    , createAttachmentRequest = 0
    , createRepository = ""
    , createModel = ""
    , createTimeout = ""
    , createStatus = Main.CreateIdle
    , createOpen = False
    , recentOpen = False
    , lookupOpen = False
    , createReturnRecent = False
    , sidebarCollapsed = False
    , mobileSidebarOpen = False
    , isMobile = False
    , createRequest = 0
    , refreshRequest = 0
    , refreshing = False
    , refreshError = Nothing
    , timeZone = Just Time.utc
    , navKey = Nothing
    , currentPath = "/"
    }


modelForCreate : String -> Main.Model
modelForCreate prompt =
    let
        base =
            modelWith sampleDetail
    in
    { base | createPrompt = prompt, createOpen = True }


modelForCreateWithModel : String -> String -> Main.Model
modelForCreateWithModel prompt model =
    let
        base =
            modelForCreate prompt
    in
    { base | createModel = model }


sampleSummary : Api.SessionSummary
sampleSummary =
    { taskId = "task-summary"
    , createdAt = "2026-01-01T00:00:00Z"
    , updatedAt = "2026-01-01T00:01:00Z"
    , state = "succeeded"
    , promptExcerpt = "summary prompt"
    , repository = Just "demo"
    , client = { label = "test-client" }
    }


suite : Test
suite =
    describe "task inspector"
        [ describe "unfinished task count"
            [ test "counts queued, starting, running, and cancelling tasks" <|
                \_ ->
                    Main.unfinishedTaskCount
                        [ { sampleSummary | taskId = "a", state = "queued" }
                        , { sampleSummary | taskId = "b", state = "starting" }
                        , { sampleSummary | taskId = "c", state = "running" }
                        , { sampleSummary | taskId = "d", state = "cancelling" }
                        ]
                        |> Expect.equal 4
            , test "ignores terminal tasks" <|
                \_ ->
                    Main.unfinishedTaskCount
                        [ { sampleSummary | taskId = "a", state = "succeeded" }
                        , { sampleSummary | taskId = "b", state = "failed" }
                        , { sampleSummary | taskId = "c", state = "cancelled" }
                        , { sampleSummary | taskId = "d", state = "interrupted" }
                        ]
                        |> Expect.equal 0
            , test "counts only unfinished tasks in a mixed list" <|
                \_ ->
                    Main.unfinishedTaskCount
                        [ { sampleSummary | taskId = "a", state = "running" }
                        , { sampleSummary | taskId = "b", state = "succeeded" }
                        , { sampleSummary | taskId = "c", state = "queued" }
                        ]
                        |> Expect.equal 2
            ]
        , describe "favicon unfinished count"
            [ test "uses the server unfinished count from the sessions page" <|
                \_ ->
                    let
                        base =
                            modelForPoll

                        page =
                            { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "queued" ]
                            , nextCursor = Nothing
                            , unfinishedCount = 7
                            }

                        ( updated, _ ) =
                            Main.update (Main.GotPollSessions 3 (Ok page)) base
                    in
                    Expect.equal 7 updated.unfinishedCount
            ]
        , describe "session polling"
                [ test "merges polled sessions without dropping loaded pages" <|
                    \_ ->
                        let
                            page =
                                { items =
                                    [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running"
                                    , pollSummary "task-c" "2026-01-01T00:02:00Z" "queued"
                                    ]
                                , nextCursor = Just "newer"
                                , unfinishedCount = 0
                                }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 3 (Ok page)) modelForPoll
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "task-a", "task-c", "task-b" ] (List.map .taskId updated.sessions)
                            , \_ -> Expect.equal (Just "next") updated.nextCursor
                            ]
                            ()
                , test "identifies unfinished rows missing from the polling page" <|
                \_ ->
                    let
                        current =
                            [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running"
                            , pollSummary "task-b" "2026-01-01T00:03:00Z" "succeeded"
                            , pollSummary "task-c" "2026-01-01T00:01:00Z" "queued"
                            ]

                        pageItems =
                            [ pollSummary "task-b" "2026-01-01T00:03:00Z" "succeeded" ]
                    in
                    Main.staleUnfinishedTaskIds current pageItems
                        |> Expect.equal [ "task-a", "task-c" ]
            , test "updates a stale polled summary from its detail response" <|
                \_ ->
                    let
                        base =
                            { modelForPoll
                                | sessions =
                                    [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running"
                                    , pollSummary "task-b" "2026-01-01T00:03:00Z" "running"
                                    ]
                            }

                        detail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | taskId = "task-a"
                                        , state = "succeeded"
                                        , updatedAt = "2026-01-01T00:05:00Z"
                                    }
                            }

                        ( updated, _ ) =
                            Main.update (Main.GotPolledSummary "task-a" (Ok detail)) base
                    in
                    Expect.equal
                        [ "succeeded", "running" ]
                        (List.map .state updated.sessions)
            , test "ignores load more while a session refresh is in flight" <|
                    \_ ->
                        let
                            loading =
                                { modelForPoll | sessionsStatus = Main.SessionsLoading False }

                            ( loaded, _ ) =
                                Main.update Main.LoadMoreSessions loading
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Main.SessionsLoading False) loaded.sessionsStatus
                            , \_ -> Expect.equal loading.sessionsRequest loaded.sessionsRequest
                            ]
                            ()
                , test "clears the cursor when a poll returns an overlapping terminal page" <|
                    \_ ->
                        let
                            page =
                                { items = [ pollSummary "task-a" "2026-01-01T00:03:00Z" "running" ]
                                , nextCursor = Nothing
                                , unfinishedCount = 0
                                }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 3 (Ok page)) modelForPoll
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "task-a" ] (List.map .taskId updated.sessions)
                            , \_ -> Expect.equal Nothing updated.nextCursor
                            ]
                            ()
                , test "keeps newer matching row data when a terminal poll replaces the list" <|
                    \_ ->
                        let
                            current =
                                pollSummary "task-a" "2026-01-01T00:05:00Z" "succeeded"

                            page =
                                { items = [ pollSummary "task-a" "2026-01-01T00:03:00Z" "running" ]
                                , nextCursor = Nothing
                                , unfinishedCount = 0
                                }

                            model =
                                { modelForPoll | sessions = [ current ] }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 3 (Ok page)) model
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "task-a" ] (List.map .taskId updated.sessions)
                            , \_ -> Expect.equal [ "succeeded" ] (List.map .state updated.sessions)
                            , \_ -> Expect.equal [ "2026-01-01T00:05:00Z" ] (List.map .updatedAt updated.sessions)
                            , \_ -> Expect.equal Nothing updated.nextCursor
                            ]
                            ()
                , test "clears loaded sessions when the first poll page is empty" <|
                    \_ ->
                        let
                            page =
                                { items = []
                                , nextCursor = Nothing
                                , unfinishedCount = 0
                                }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 3 (Ok page)) modelForPoll
                        in
                        Expect.all
                            [ \_ -> Expect.equal [] updated.sessions
                            , \_ -> Expect.equal Nothing updated.nextCursor
                            ]
                            ()
                , test "resets pagination when a poll page is disjoint from loaded sessions" <|
                    \_ ->
                        let
                            page =
                                { items =
                                    [ pollSummary "task-new-a" "2026-01-01T00:03:00Z" "queued"
                                    , pollSummary "task-new-b" "2026-01-01T00:02:00Z" "running"
                                    ]
                                , nextCursor = Just "poll-next"
                                , unfinishedCount = 0
                                }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 3 (Ok page)) modelForPoll
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "task-new-a", "task-new-b" ] (List.map .taskId updated.sessions)
                            , \_ -> Expect.equal (Just "poll-next") updated.nextCursor
                            ]
                            ()
                , test "manual page loading invalidates an in-flight poll" <|
        \_ ->
            let
                ( loading, _ ) =
                    Main.update Main.LoadMoreSessions { modelForPoll | pollInFlight = True, pollRequest = 3 }

                page =
                    { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running" ]
                    , nextCursor = Just "polled"
                    , unfinishedCount = 0
                    }

                ( afterStalePoll, _ ) =
                    Main.update (Main.GotPollSessions 3 (Ok page)) loading
            in
            Expect.all
                [ \_ -> Expect.equal 4 afterStalePoll.pollRequest
                , \_ -> Expect.equal False afterStalePoll.pollInFlight
                , \_ -> Expect.equal (Main.SessionsLoading True) afterStalePoll.sessionsStatus
                ]
                ()
    , test "adopts a cursor when an empty initial list becomes populated" <|
        \_ ->
            let
                empty =
                    { modelForPoll
                        | sessions = []
                        , nextCursor = Nothing
                        , sessionsStatus = Main.SessionsReady
                    }

                page =
                    { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "queued" ]
                    , nextCursor = Just "populated"
                    , unfinishedCount = 0
                    }

                ( updated, _ ) =
                    Main.update (Main.GotPollSessions 3 (Ok page)) empty
            in
            Expect.all
                [ \_ -> Expect.equal [ "task-a" ] (List.map .taskId updated.sessions)
                , \_ -> Expect.equal (Just "populated") updated.nextCursor
                ]
                ()
    , test "adopts a recovered cursor after an initial list failure" <|
        \_ ->
            let
                failed =
                    { modelForPoll
                        | sessions = []
                        , nextCursor = Nothing
                        , sessionsStatus = Main.SessionsFailed Api.BackendUnavailable
                    }

                page =
                    { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "queued" ]
                    , nextCursor = Just "recovered"
                    , unfinishedCount = 0
                    }

                ( updated, _ ) =
                    Main.update (Main.GotPollSessions 3 (Ok page)) failed
            in
            Expect.all
                [ \_ -> Expect.equal [ "task-a" ] (List.map .taskId updated.sessions)
                , \_ -> Expect.equal (Just "recovered") updated.nextCursor
                ]
                ()
    , test "does not start overlapping polls" <|
        \_ ->
            let
                ( updated, _ ) =
                    Main.update Main.Poll { modelForPoll | pollInFlight = True, pollRequest = 3 }
            in
            Expect.all
                [ \_ -> Expect.equal 3 updated.pollRequest
                , \_ -> Expect.equal True updated.pollInFlight
                ]
                ()
    , test "ignores a stale poll response" <|
                    \_ ->
                        let
                            page =
                                { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running" ]
                                , nextCursor = Nothing
                                , unfinishedCount = 0
                                }

                            ( updated, _ ) =
                                Main.update (Main.GotPollSessions 2 (Ok page)) modelForPoll
                        in
                        Expect.equal modelForPoll.sessions updated.sessions
                ]
        , describe "polling resilience"
            [ test "backs off after a failed poll and resumes after success" <|
                \_ ->
                    let
                        ( failed, _ ) =
                            Main.update (Main.GotPollSessions 3 (Err Api.BackendUnavailable)) modelForPoll

                        ( skipped, _ ) =
                            Main.update Main.Poll failed

                        page =
                            { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running" ]
                            , nextCursor = Nothing
                            , unfinishedCount = 0
                            }

                        ( recovered, _ ) =
                            Main.update (Main.GotPollSessions 4 (Ok page)) { failed | pollRequest = 4 }
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 failed.pollSkip
                        , \_ -> Expect.equal 1 failed.pollFailures
                        , \_ -> Expect.equal 0 skipped.pollSkip
                        , \_ -> Expect.equal 3 skipped.pollRequest
                        , \_ -> Expect.equal 0 recovered.pollSkip
                        , \_ -> Expect.equal 0 recovered.pollFailures
                        ]
                        ()
            , test "pauses polling while the page is hidden" <|
                \_ ->
                    let
                        visible =
                            { modelForPoll
                                | refreshRequest = 2
                                , logsRequest = 3
                                , logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsReady
                            }

                        ( hidden, _ ) =
                            Main.update (Main.VisibilityChanged Browser.Events.Hidden) visible

                        ( hiddenPoll, _ ) =
                            Main.update Main.Poll hidden
                    in
                    Expect.all
                        [ \_ -> Expect.equal False hiddenPoll.pageVisible
                        , \_ -> Expect.equal 3 hiddenPoll.pollRequest
                        , \_ -> Expect.equal 2 hiddenPoll.refreshRequest
                        , \_ -> Expect.equal 3 hiddenPoll.logsRequest
                        , \_ -> Expect.equal False hiddenPoll.pollInFlight
                        ]
                        ()
            , test "detail and log failures back off automatic polling" <|
                \_ ->
                    let
                        ( detailFailed, _ ) =
                            Main.update
                                (Main.GotRefresh 1 "task-example" (Err Api.BackendUnavailable))
                                { modelForPoll | refreshRequest = 1 }

                        ( detailSkipped, _ ) =
                            Main.update Main.Poll detailFailed

                        ( logFailed, _ ) =
                            Main.update
                                (Main.GotLogs 1 "task-example" False (Err Api.BackendUnavailable))
                                { modelForPoll | logsTaskId = Just "task-example", logsRequest = 1 }

                        ( logSkipped, _ ) =
                            Main.update Main.Poll logFailed
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 detailFailed.detailPollSkip
                        , \_ -> Expect.equal 1 detailSkipped.refreshRequest
                        , \_ -> Expect.equal 1 logFailed.logsPollSkip
                        , \_ -> Expect.equal 1 logSkipped.logsRequest
                        ]
                        ()
            , test "preserves detail backoff across a successful list poll" <|
                \_ ->
                    let
                        ( detailFailed, _ ) =
                            Main.update
                                (Main.GotRefresh 1 "task-example" (Err Api.BackendUnavailable))
                                { modelForPoll | refreshRequest = 1 }

                        page =
                            { items = [ pollSummary "task-a" "2026-01-01T00:02:00Z" "running" ]
                            , nextCursor = Nothing
                            , unfinishedCount = 0
                            }

                        ( listSucceeded, _ ) =
                            Main.update (Main.GotPollSessions 4 (Ok page)) { detailFailed | pollRequest = 4 }

                        ( afterPoll, _ ) =
                            Main.update Main.Poll listSucceeded
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 listSucceeded.detailPollSkip
                        , \_ -> Expect.equal 0 afterPoll.detailPollSkip
                        , \_ -> Expect.equal 1 afterPoll.refreshRequest
                        ]
                        ()
            , test "retains only the newest log entries" <|
                \_ ->
                    let
                        entries =
                            List.map (\index -> sampleLog index ("line " ++ String.fromInt index)) (List.range 1 5001)

                        model =
                            { modelForPoll | logsTaskId = Just "task-example", logsRequest = 1, logs = [] }

                        page =
                            sampleLogsPage entries "5001"

                        ( updated, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok page)) model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 5000 (List.length updated.logs)
                        , \_ -> Expect.equal (Just 2) (List.head updated.logs |> Maybe.map .seq)
                        ]
                        ()
            ]
        , describe "request ordering"
            [ test "ignores an older same-ID error while a newer request is pending" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        typed =
                            Tuple.first (Main.update (Main.InputChanged "task-request") start)

                        firstLoading =
                            Tuple.first (Main.update Main.Load typed)

                        secondLoading =
                            Tuple.first (Main.update Main.Load firstLoading)

                        afterOld =
                            Tuple.first (Main.update (Main.GotSession 1 "task-request" (Err Api.TaskNotFound)) secondLoading)

                        afterNew =
                            Tuple.first (Main.update (Main.GotSession 2 "task-request" (Ok sampleDetail)) afterOld)
                    in
                    Expect.all
                        [ \_ ->
                            case afterOld.status of
                                Main.Loading taskId requestId ->
                                    Expect.equal ( "task-request", 2 ) ( taskId, requestId )

                                _ ->
                                    Expect.fail "the older response replaced the pending state"
                        , \_ ->
                            case afterNew.status of
                                Main.Loaded detail ->
                                    Expect.equal (Just "attempt-two") (Maybe.map .attemptId (Api.currentAttempt detail))

                                _ ->
                                    Expect.fail "the newer response was not accepted"
                        ]
                        ()
            , test "keeps a loaded result after an older response arrives" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        typed =
                            Tuple.first (Main.update (Main.InputChanged "task-request") start)

                        firstLoading =
                            Tuple.first (Main.update Main.Load typed)

                        secondLoading =
                            Tuple.first (Main.update Main.Load firstLoading)

                        loaded =
                            Tuple.first (Main.update (Main.GotSession 2 "task-request" (Ok sampleDetail)) secondLoading)

                        afterOld =
                            Tuple.first (Main.update (Main.GotSession 1 "task-request" (Err Api.TaskNotFound)) loaded)
                    in
                    case afterOld.status of
                        Main.Loaded detail ->
                            Expect.equal (Just "attempt-two") (Maybe.map .attemptId (Api.currentAttempt detail))

                        _ ->
                            Expect.fail "the older response replaced the loaded result"
            ]
        , describe "current attempt marker"
            [ test "renders no marker for zero attempts" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith { sampleDetail | attempts = [] }))
                        |> Query.findAll [ Selector.class "current-badge" ]
                        |> Query.count (Expect.equal 0)
            , test "renders one marker for one attempt" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith { sampleDetail | attempts = [ sampleAttempt "attempt-one" ] }))
                        |> Query.findAll [ Selector.class "current-badge" ]
                        |> Query.count (Expect.equal 1)
            , test "renders one marker on the last of two attempts" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith sampleDetail))
                        |> Query.findAll [ Selector.class "current-badge" ]
                        |> Query.count (Expect.equal 1)
            , test "places the marker on the second attempt row only" <|
                \_ ->
                    let
                        rows =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                                |> Query.findAll [ Selector.class "attempt" ]
                    in
                    Expect.all
                        [ \_ -> Query.index 0 rows |> Query.hasNot [ Selector.class "current-badge" ]
                        , \_ ->
                            Query.index 0 rows
                                |> Query.has [ Selector.text "attempt-one" ]
                        , \_ -> Query.index 1 rows |> Query.has [ Selector.class "current-badge" ]
                        , \_ ->
                            Query.index 1 rows
                                |> Query.has [ Selector.text "attempt-two" ]
                        ]
                        ()
            , test "keeps the earlier attempt visible" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith sampleDetail))
                        |> Query.findAll [ Selector.class "attempt" ]
                        |> Query.count (Expect.equal 2)
            ]
        , describe "attempt step"
            [ test "renders the recorded step on its attempt row" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith stepDetail))
                        |> Query.findAll [ Selector.class "attempt" ]
                        |> Query.index 1
                        |> Query.has [ Selector.text "step: running tests" ]
            , test "marks a missing step on the other attempt row" <|
                \_ ->
                    Query.fromHtml (Main.view (modelWith stepDetail))
                        |> Query.findAll [ Selector.class "attempt" ]
                        |> Query.index 0
                        |> Query.has [ Selector.text "step: not reported" ]
            ]
        , describe "additional instructions"
            [ test "offers an instruction field for a finished task" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        page =
                            Query.fromHtml (Main.view base)
                    in
                    Expect.all
                        [ \_ ->
                            page
                                |> Query.find [ Selector.id "additional-instruction" ]
                                |> Query.has [ Selector.disabled False ]
                        , \_ ->
                            page
                                |> Query.find [ Selector.class "send-button" ]
                                |> Query.has [ Selector.disabled False ]
                        ]
                        ()
            , test "keeps the composer enabled during a background refresh" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        page =
                            Query.fromHtml (Main.view { base | refreshing = True })
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "additional-instruction" ] |> Query.has [ Selector.disabled False ]
                        , \_ -> page |> Query.find [ Selector.class "model-trigger" ] |> Query.has [ Selector.disabled False ]
                        ]
                        ()

            , test "allows interrupting a running task with an instruction" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail
                                |> (\baseModel -> { baseModel | instructionDraft = "stop and adjust" })

                        page =
                            Query.fromHtml (Main.view base)

                        ( pending, _ ) =
                            Main.update Main.SendInstruction base
                    in
                    Expect.all
                        [ \_ ->
                            page
                                |> Query.find [ Selector.id "additional-instruction" ]
                                |> Query.has [ Selector.disabled False ]
                        , \_ ->
                            page
                                |> Query.find [ Selector.id "additional-instruction" ]
                                |> Query.has [ Selector.attribute (Attributes.attribute "placeholder" "Interrupt with instruction") ]
                        , \_ ->
                            page
                                |> Query.find [ Selector.class "send-button" ]
                                |> Query.has [ Selector.disabled False ]
                        , \_ -> Expect.equal (Main.InstructionPending "attempt-one") pending.instructionStatus
                        ]
                        ()
            , test "blocks cancel actions while an interrupt instruction is pending" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail
                                |> (\baseModel ->
                                        { baseModel
                                            | instructionDraft = "stop and adjust"
                                            , instructionStatus = Main.InstructionPending "attempt-one"
                                            , instructionTaskId = Just "task-example"
                                        }
                                   )

                        page =
                            Query.fromHtml (Main.view base)

                        confirmingPage =
                            Query.fromHtml (Main.view { base | cancelStatus = Main.CancelConfirming })

                        failedPage =
                            Query.fromHtml (Main.view { base | cancelStatus = Main.CancelFailed Api.BackendUnavailable })

                        ( afterCancel, _ ) =
                            Main.update Main.CancelTask base

                        ( afterConfirm, _ ) =
                            Main.update Main.ConfirmCancel { base | cancelStatus = Main.CancelConfirming }
                    in
                    Expect.all
                        [ \_ -> page |> Query.hasNot [ Selector.text "Cancel task" ]
                        , \_ -> confirmingPage |> Query.hasNot [ Selector.text "Confirm cancel" ]
                        , \_ -> confirmingPage |> Query.hasNot [ Selector.text "Keep running" ]
                        , \_ -> failedPage |> Query.hasNot [ Selector.text "Try again" ]
                        , \_ -> Expect.equal Main.CancelIdle afterCancel.cancelStatus
                        , \_ -> Expect.equal Main.CancelConfirming afterConfirm.cancelStatus
                        ]
                        ()
            , test "records a pending instruction against the current attempt" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        ( pending, _ ) =
                            Main.update Main.SendInstruction base
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.InstructionPending "attempt-two") pending.instructionStatus
                        , \_ -> Expect.equal (Just "task-example") pending.instructionTaskId
                        , \_ -> Expect.equal "next" pending.instructionDraft
                        ]
                        ()
            , test "accepts a new instruction attempt" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        ( pending, _ ) =
                            Main.update Main.SendInstruction base

                        ( accepted, _ ) =
                            Main.update (Main.GotInstruction pending.instructionRequest "task-example" (Ok resumeAcknowledgement)) pending
                    in
                    Expect.equal (Main.InstructionRequested "attempt-three") accepted.instructionStatus
            , test "resolves an instruction acknowledgement when polling already saw the attempt" <|
                \_ ->
                    let
                        base =
                            modelWith resumedThree

                        pending =
                            { base
                                | instructionDraft = "next"
                                , instructionRequest = 1
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionPending "attempt-two"
                            }

                        ( accepted, _ ) =
                            Main.update (Main.GotInstruction 1 "task-example" (Ok resumeAcknowledgement)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.InstructionIdle accepted.instructionStatus
                        , \_ -> Expect.equal "" accepted.instructionDraft
                        , \_ ->
                            case accepted.status of
                                Main.Loaded detail ->
                                    Expect.equal (Just "attempt-three") (Api.currentAttempt detail |> Maybe.map .attemptId)

                                _ ->
                                    Expect.fail "the newer detail was lost"
                        ]
                        ()
            , test "resolves a late instruction acknowledgement after a further attempt" <|
                \_ ->
                    let
                        thirdBase =
                            sampleAttempt "attempt-three"

                        third =
                            { thirdBase
                                | state = "succeeded"
                                , prompt = Just "next"
                                , finishedAt = Just "2026-01-01T00:01:00Z"
                            }

                        fourth =
                            { attemptId = "attempt-four"
                            , state = "running"
                            , step = Nothing
                            , prompt = Nothing
                            , startedAt = Just "2026-01-01T00:02:00Z"
                            , finishedAt = Nothing
                            , attachments = []
                            }

                        detail =
                            { sampleDetail
                                | session = { sampleSession | state = "running" }
                                , attempts = [ sampleAttempt "attempt-one", sampleAttempt "attempt-two", third, fourth ]
                            }

                        base =
                            modelWith detail

                        pending =
                            { base
                                | instructionDraft = "next"
                                , instructionRequest = 1
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionPending "attempt-two"
                            }

                        ( accepted, _ ) =
                            Main.update (Main.GotInstruction 1 "task-example" (Ok resumeAcknowledgement)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.InstructionIdle accepted.instructionStatus
                        , \_ -> Expect.equal "" accepted.instructionDraft
                        , \_ ->
                            case accepted.status of
                                Main.Loaded current ->
                                    Expect.equal (Just "attempt-four") (Api.currentAttempt current |> Maybe.map .attemptId)

                                _ ->
                                    Expect.fail "the newer detail was lost"
                        ]
                        ()
            , test "ignores draft edits while an instruction is pending" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        pending =
                            { base
                                | instructionDraft = "sent"
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionPending "attempt-two"
                            }

                        ( edited, _ ) =
                            Main.update (Main.InstructionChanged "later") pending
                    in
                    Expect.equal "sent" edited.instructionDraft
            , test "blocks task switching while an instruction is pending" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        ( pending, _ ) =
                            Main.update Main.SendInstruction base

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.InstructionPending "attempt-two") switched.instructionStatus
                        , \_ -> Expect.equal (Just "task-example") switched.instructionTaskId
                        , \_ -> Expect.equal "next" switched.instructionDraft
                        ]
                        ()
            ]
        , describe "workspace editing"
            [ test "shows a repository file tree and editor" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceStatus = Main.WorkspaceReady
                                , workspaceEntries =
                                    [ { name = "src", path = "src", kind = Api.WorkspaceDirectoryEntry, size = Nothing }
                                    , { name = "README.md", path = "README.md", kind = Api.WorkspaceFileEntry, size = Just 12 }
                                    ]
                                , selectedFilePath = Just "README.md"
                                , fileContent = "# hello"
                                , fileBaseline = "# hello"
                                , fileStatus = Main.FileReady
                            }

                        page =
                            Query.fromHtml (Main.view model)
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.text "src" ]
                        , \_ -> page |> Query.has [ Selector.text "README.md" ]
                        , \_ -> page |> Query.find [ Selector.id "file-editor" ] |> Query.has [ Selector.attribute (Attributes.value "# hello") ]
                        ]
                        ()
            , test "blocks task and file switching while a file is dirty" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceStatus = Main.WorkspaceReady
                                , workspaceEntries = [ { name = "README.md", path = "README.md", kind = Api.WorkspaceFileEntry, size = Just 2 } ]
                                , selectedFilePath = Just "README.md"
                                , fileContent = "next"
                                , fileBaseline = "old"
                            }

                        ( afterTask, _ ) =
                            Main.update (Main.SelectSession "task-other") model

                        ( afterFile, _ ) =
                            Main.update (Main.LoadWorkspaceFile "other.txt") model

                        ( afterDirectory, _ ) =
                            Main.update (Main.OpenWorkspaceDirectory "src") model
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just "README.md") afterTask.selectedFilePath
                        , \_ -> Expect.equal (Just "README.md") afterFile.selectedFilePath
                        , \_ -> Expect.equal "" afterDirectory.workspaceDir
                        ]
                        ()

            , test "preserves a dirty draft when the attempt changes" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        dirty =
                            { base
                                | refreshRequest = 1
                                , workspaceStatus = Main.WorkspaceReady
                                , workspaceEntries = []
                                , selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "original"
                                , fileStatus = Main.FileReady
                            }

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok resumedThree)) dirty

                        ( afterSave, _ ) =
                            Main.update Main.SaveFile refreshed
                    in
                    Expect.all
                        [ \_ -> Expect.equal "draft" refreshed.fileContent
                        , \_ -> Expect.equal "original" refreshed.fileBaseline
                        , \_ -> Expect.equal (Just "README.md") refreshed.selectedFilePath
                        , \_ -> Expect.equal Main.FileIdle refreshed.fileStatus
                        , \_ -> Expect.equal Main.WorkspaceIdle refreshed.workspaceStatus
                        , \_ -> Expect.equal refreshed.fileRequest afterSave.fileRequest
                        , \_ -> Expect.equal Main.FileIdle afterSave.fileStatus
                        ]
                        ()
            , test "does not dismiss a pending instruction as unknown" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        pending =
                            { base
                                | instructionStatus = Main.InstructionPending "attempt-two"
                                , instructionTaskId = Just "task-example"
                            }

                        ( dismissed, _ ) =
                            Main.update Main.DismissInstructionUnknown pending
                    in
                    Expect.equal (Main.InstructionPending "attempt-two") dismissed.instructionStatus

            , test "keeps a pending instruction guard across lookup and an invalid task ID" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        pending =
                            { base
                                | instructionDraft = "next"
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionPending "attempt-two"
                            }

                        ( looked, _ ) =
                            Main.update Main.ShowLookup pending

                        ( typed, _ ) =
                            Main.update (Main.InputChanged "//invalid") looked

                        ( loaded, _ ) =
                            Main.update Main.Load typed

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-other") loaded
                    in
                    Expect.all
                        [ \_ -> Expect.equal False looked.lookupOpen
                        , \_ ->
                            case loaded.status of
                                Main.Loaded detail ->
                                    Expect.equal "task-example" detail.session.taskId

                                _ ->
                                    Expect.fail "the invalid load replaced the task detail"
                        , \_ -> Expect.equal (Main.InstructionPending "attempt-two") loaded.instructionStatus
                        , \_ -> Expect.equal "next" loaded.instructionDraft
                        , \_ ->
                            case selected.status of
                                Main.Loaded detail ->
                                    Expect.equal "task-example" detail.session.taskId

                                _ ->
                                    Expect.fail "task switching was not blocked"
                        ]
                        ()
            , test "keeps an unknown instruction guard across lookup and an invalid task ID" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        unknown =
                            { base
                                | instructionDraft = "next"
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionUnknown "attempt-two"
                            }

                        ( looked, _ ) =
                            Main.update Main.ShowLookup unknown

                        ( typed, _ ) =
                            Main.update (Main.InputChanged "//invalid") looked

                        ( loaded, _ ) =
                            Main.update Main.Load typed

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-other") loaded
                    in
                    Expect.all
                        [ \_ -> Expect.equal False looked.lookupOpen
                        , \_ ->
                            case loaded.status of
                                Main.Loaded detail ->
                                    Expect.equal "task-example" detail.session.taskId

                                _ ->
                                    Expect.fail "the invalid load replaced the task detail"
                        , \_ -> Expect.equal (Main.InstructionUnknown "attempt-two") loaded.instructionStatus
                        , \_ -> Expect.equal "next" loaded.instructionDraft
                        , \_ ->
                            case selected.status of
                                Main.Loaded detail ->
                                    Expect.equal "task-example" detail.session.taskId

                                _ ->
                                    Expect.fail "task switching was not blocked"
                        , \_ -> Expect.equal (Main.InstructionUnknown "attempt-two") selected.instructionStatus
                        ]
                        ()
            , test "does not clear a saving state when a workspace listing arrives" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        saving =
                            { base
                                | workspaceRequest = 0
                                , workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceLoading
                                , selectedFilePath = Just "README.md"
                                , fileContent = "next"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileSaving "next"
                            }

                        ( updated, _ ) =
                            Main.update (Main.GotWorkspace 0 "task-example" (Ok { entries = [] })) saving
                    in
                    Expect.equal (Main.FileSaving "next") updated.fileStatus
            , test "lets the operator dismiss an unknown instruction outcome" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        unknown =
                            { base
                                | instructionDraft = "next"
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionUnknown "attempt-two"
                            }

                        ( dismissed, _ ) =
                            Main.update Main.DismissInstructionUnknown unknown
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.InstructionIdle dismissed.instructionStatus
                        , \_ -> Expect.equal "next" dismissed.instructionDraft
                        ]
                        ()

            , test "tracks save state without clearing later edits" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "next"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileReady
                            }

                        ( pending, _ ) =
                            Main.update Main.SaveFile model

                        ( edited, _ ) =
                            Main.update (Main.FileContentChanged "later") pending

                        ( saved, _ ) =
                            Main.update (Main.GotSaveFile pending.fileRequest "task-example" (Ok { path = "README.md", size = 4 })) edited
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.FileSaving "next") pending.fileStatus
                        , \_ -> Expect.equal "next" saved.fileBaseline
                        , \_ -> Expect.equal "later" saved.fileContent
                        ]
                        ()
            , test "keeps the editor content after a conflict" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "next"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileReady
                            }

                        ( pending, _ ) =
                            Main.update Main.SaveFile model

                        ( failed, _ ) =
                            Main.update (Main.GotSaveFile pending.fileRequest "task-example" (Err Api.FileConflict)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal "next" failed.fileContent
                        , \_ -> Expect.equal (Main.FileSaveFailed Api.FileConflict) failed.fileStatus
                        ]
                        ()
            , test "keeps a draft when reloading the same file fails" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileReady
                            }

                        ( loading, _ ) =
                            Main.update (Main.LoadWorkspaceFile "README.md") model

                        ( failed, _ ) =
                            Main.update
                                (Main.GotWorkspaceFile loading.fileRequest "task-example" "README.md" (Err Api.BackendUnavailable))
                                loading
                    in
                    Expect.all
                        [ \_ -> Expect.equal "draft" loading.fileContent
                        , \_ -> Expect.equal "old" loading.fileBaseline
                        , \_ -> Expect.equal "draft" failed.fileContent
                        , \_ -> Expect.equal "old" failed.fileBaseline
                        , \_ -> Expect.equal (Main.FileLoadFailed Api.BackendUnavailable) failed.fileStatus
                        , \_ ->
                            Query.fromHtml (Main.view failed)
                                |> Query.find [ Selector.id "file-draft-recovery" ]
                                |> Query.has [ Selector.attribute (Attributes.value "draft") ]
                        ]
                        ()
            , test "does not save while a file reload is in flight" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileLoading "README.md"
                            }

                        ( afterSave, _ ) =
                            Main.update Main.SaveFile model
                    in
                    Expect.all
                        [ \_ -> Expect.equal model.fileRequest afterSave.fileRequest
                        , \_ -> Expect.equal model.fileStatus afterSave.fileStatus
                        ]
                        ()
            , test "preserves CRLF when saving a uniformly CRLF file" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "A\r\nb\r\n" (Main.encodeDraftForSave "a\r\nb\r\n" "A\nb\n")
                        , \_ -> Expect.equal "A\nb\n" (Main.encodeDraftForSave "a\nb\n" "A\nb\n")
                        , \_ -> Expect.equal "A\nb\n" (Main.encodeDraftForSave "a\r\nb\n" "A\nb\n")
                        ]
                        ()
            , test "does not mark an unchanged CRLF file dirty" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "a\r\nb\r\n"
                                , fileBaseline = "a\r\nb\r\n"
                                , fileStatus = Main.FileReady
                            }

                        ( afterSave, _ ) =
                            Main.update Main.SaveFile model
                    in
                    Expect.all
                        [ \_ -> Expect.equal model.fileRequest afterSave.fileRequest
                        , \_ -> Expect.equal Main.FileReady afterSave.fileStatus
                        ]
                        ()
            , test "treats reverted mixed-ending content as clean" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "a\nb\n"
                                , fileBaseline = "a\r\nb\n"
                                , fileStatus = Main.FileReady
                            }

                        ( afterSave, _ ) =
                            Main.update Main.SaveFile model
                    in
                    Expect.equal model.fileRequest afterSave.fileRequest
            , test "marks mixed-ending files explicitly when saving" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "A\nb\n"
                                , fileBaseline = "a\r\nb\n"
                                , fileStatus = Main.FileReady
                            }
                    in
                    Query.fromHtml (Main.view model)
                        |> Query.has [ Selector.text "This file has mixed line endings. Saving normalizes them to LF." ]
            , test "shows a retained draft when the workspace listing is unavailable" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceStatus = Main.WorkspaceFailed Api.BackendUnavailable
                                , selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileIdle
                            }

                        page =
                            Query.fromHtml (Main.view model)
                    in
                    Expect.all
                        [ \_ ->
                            page
                                |> Query.find [ Selector.id "file-draft-recovery" ]
                                |> Query.has [ Selector.attribute (Attributes.value "draft") ]
                        , \_ -> page |> Query.has [ Selector.text "Discard draft" ]
                        ]
                        ()
            , test "shows a retained draft when the task is interrupted" <|
                \_ ->
                    let
                        interruptedAttempt =
                            sampleAttempt "attempt-one"

                        detail =
                            { sampleDetail
                                | session = { sampleSession | state = "interrupted", repository = Just "demo" }
                                , attempts = [ { interruptedAttempt | state = "interrupted" } ]
                            }

                        base =
                            modelWith detail

                        model =
                            { base
                                | selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileIdle
                            }
                    in
                    Query.fromHtml (Main.view model)
                        |> Query.find [ Selector.id "file-draft-recovery" ]
                        |> Query.has [ Selector.attribute (Attributes.value "draft") ]
            , test "discards a retained draft and allows navigation" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | repository = Just "demo" } }

                        base =
                            modelWith detail

                        model =
                            { base
                                | workspaceStatus = Main.WorkspaceFailed Api.BackendUnavailable
                                , selectedFilePath = Just "README.md"
                                , fileContent = "draft"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileIdle
                            }

                        ( discarded, _ ) =
                            Main.update Main.DiscardFileDraft model

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-other") discarded
                    in
                    Expect.all
                        [ \_ -> Expect.equal Nothing discarded.selectedFilePath
                        , \_ -> Expect.equal "" discarded.fileContent
                        , \_ ->
                            case selected.status of
                                Main.Loading "task-other" _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "navigation stayed blocked"
                        ]
                        ()
            ]

        , describe "conversation layout"
            [ test "hides the desktop sidebar and exposes the topbar toggle" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        page =
                            Query.fromHtml (Main.view { base | sidebarCollapsed = True })
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.class "sidebar-collapsed" ]
                        , \_ -> page |> Query.has [ Selector.id "topbar-sidebar-toggle" ]
                        ]
                        ()
            , test "orders a later prompt after the previous run when started_at is missing" <|
                \_ ->
                    let
                        firstBase =
                            sampleAttempt "attempt-one"

                        first =
                            { firstBase | finishedAt = Just "2026-01-01T00:00:30Z" }

                        second =
                            { attemptId = "attempt-two"
                            , state = "succeeded"
                            , step = Nothing
                            , prompt = Just "next"
                            , startedAt = Nothing
                            , finishedAt = Just "2026-01-01T00:01:00Z"
                            , attachments = []
                            }

                        detail =
                            { sampleDetail | attempts = [ first, second ] }

                        children =
                            Query.fromHtml (Main.view (modelWith detail))
                                |> Query.find [ Selector.class "conversation-thread" ]
                                |> Query.children []
                    in
                    Expect.all
                        [ \_ -> children |> Query.index 1 |> Query.has [ Selector.text "Run #1" ]
                        , \_ -> children |> Query.index 2 |> Query.has [ Selector.text "next" ]
                        , \_ -> children |> Query.index 3 |> Query.has [ Selector.text "Run #2" ]
                        ]
                        ()
            , test "shows the initial prompt once and run cards for attempts" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                    in
                    Expect.all
                        [ \_ -> page |> Query.findAll [ Selector.text "do the work" ] |> Query.count (Expect.equal 1)
                        , \_ -> page |> Query.findAll [ Selector.class "attempt" ] |> Query.count (Expect.equal 2)
                        ]
                        ()
            , test "labels a fixed resume prompt as a resume event" <|
                \_ ->
                    let
                        resumeAttempt =
                            sampleAttempt "attempt-two"

                        resumed =
                            { sampleDetail
                                | attempts =
                                    [ sampleAttempt "attempt-one"
                                    , { resumeAttempt | prompt = Just "Continue the previous task from where it stopped." }
                                    ]
                            }

                        page =
                            Query.fromHtml (Main.view (modelWith resumed))
                    in
                    page |> Query.has [ Selector.text "Resume" ]
            , test "disables the composer while a file is dirty" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | instructionDraft = "next"
                                        , selectedFilePath = Just "README.md"
                                        , fileContent = "new"
                                        , fileBaseline = "old"
                                    }
                                )
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.class "send-button" ] |> Query.has [ Selector.disabled True ]
                        , \_ -> page |> Query.has [ Selector.text "Save or reload the edited file before sending an instruction." ]
                        ]
                        ()
            , test "places task status and refresh above the composer input" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                    in
                    Expect.all
                        [ \_ ->
                            page
                                |> Query.find [ Selector.class "conversation-scroll" ]
                                |> Query.hasNot [ Selector.class "state-row" ]
                        , \_ ->
                            page
                                |> Query.find [ Selector.class "composer-status" ]
                                |> Query.has
                                    [ Selector.class "state-row"
                                    , Selector.text "succeeded"
                                    , Selector.text "task-example"
                                    , Selector.text "client: test-client"
                                    , Selector.text "Refresh"
                                    ]
                        , \_ ->
                            page
                                |> Query.find [ Selector.class "composer-shell" ]
                                |> Query.has [ Selector.class "composer-status" ]
                        ]
                        ()
            ]

        , describe "chat log rendering"
            [ test "renders assistant text and tool cards from logs" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        logs =
                            [ { seq = 1
                              , ts = "2026-01-01T00:00:00Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Checking the workspace."}]}}"""
                              }
                            , { seq = 2
                              , ts = "2026-01-01T00:00:01Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_start","toolCallId":"call-1","toolName":"bash","args":{"command":"git status --short"}}"""
                              }
                            , { seq = 3
                              , ts = "2026-01-01T00:00:02Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_end","toolCallId":"call-1","toolName":"bash","isError":false,"result":{"content":[{"type":"text","text":" M src/Main.elm"}]}}"""
                              }
                            ]

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | logs = logs
                                        , logsTaskId = Just "task-example"
                                        , logsStatus = Main.LogsReady
                                    }
                                )
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.text "Checking the workspace." ]
                        , \_ -> page |> Query.has [ Selector.text "bash" ]
                        , \_ -> page |> Query.has [ Selector.text "git status --short" ]
                        ]
                        ()
            , test "falls back to structured tool output when content has no text" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        logs =
                            [ { seq = 1
                              , ts = "2026-01-01T00:00:01Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_start","toolCallId":"call-1","toolName":"read","args":{"path":"README.md"}}"""
                              }
                            , { seq = 2
                              , ts = "2026-01-01T00:00:02Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_end","toolCallId":"call-1","toolName":"read","isError":false,"result":{"content":[],"structuredContent":{"output":"structured value"}}}"""
                              }
                            ]

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | logs = logs
                                        , logsTaskId = Just "task-example"
                                        , logsStatus = Main.LogsReady
                                    }
                                )
                    in
                    page |> Query.has [ Selector.text "structured value" ]
            , test "ignores tool_execution_update records when building tool cards" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        logs =
                            [ { seq = 1
                              , ts = "2026-01-01T00:00:01Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_start","toolCallId":"call-1","toolName":"bash","args":{"command":"git status"}}"""
                              }
                            , { seq = 2
                              , ts = "2026-01-01T00:00:02Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_update","toolCallId":"call-1","toolName":"bash","args":{"command":"git status"}}"""
                              }
                            , { seq = 3
                              , ts = "2026-01-01T00:00:03Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"tool_execution_end","toolCallId":"call-1","toolName":"bash","isError":false,"result":{"content":[{"type":"text","text":"clean"}]}}"""
                              }
                            ]

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | logs = logs
                                        , logsTaskId = Just "task-example"
                                        , logsStatus = Main.LogsReady
                                    }
                                )
                    in
                    page
                        |> Query.findAll [ Selector.class "chat-tool" ]
                        |> Query.count (Expect.equal 1)
            , test "does not duplicate a turn_end copy of an assistant message" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        logs =
                            [ { seq = 1
                              , ts = "2026-01-01T00:00:00Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Same answer."}]}}"""
                              }
                            , { seq = 2
                              , ts = "2026-01-01T00:00:00Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"turn_end","message":{"role":"assistant","content":[{"type":"text","text":"Same answer."}]}}"""
                              }
                            ]

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | logs = logs
                                        , logsTaskId = Just "task-example"
                                        , logsStatus = Main.LogsReady
                                    }
                                )
                    in
                    page
                        |> Query.findAll [ Selector.class "chat-message-body", Selector.text "Same answer." ]
                        |> Query.count (Expect.equal 1)
            , test "keeps identical text from distinct message_end events" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        logs =
                            [ { seq = 1
                              , ts = "2026-01-01T00:00:00Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Same answer."}]}}"""
                              }
                            , { seq = 2
                              , ts = "2026-01-01T00:00:01Z"
                              , stream = "agent"
                              , level = "info"
                              , message = """{"type":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Same answer."}]}}"""
                              }
                            ]

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | logs = logs
                                        , logsTaskId = Just "task-example"
                                        , logsStatus = Main.LogsReady
                                    }
                                )
                    in
                    page
                        |> Query.findAll [ Selector.class "chat-message-body", Selector.text "Same answer." ]
                        |> Query.count (Expect.equal 2)

            , test "sends the prompt with Command+Enter" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        page =
                            Query.fromHtml (Main.view base)
                    in
                    page
                        |> Query.find [ Selector.id "additional-instruction" ]
                        |> Event.simulate
                            (Event.custom "keydown"
                                (Encode.object
                                    [ ( "key", Encode.string "Enter" )
                                    , ( "metaKey", Encode.bool True )
                                    ]
                                )
                            )
                        |> Event.expect Main.SendInstruction
            , test "does not send on an IME-confirming Enter key" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        page =
                            Query.fromHtml (Main.view base)
                    in
                    page
                        |> Query.find [ Selector.id "additional-instruction" ]
                        |> Event.simulate
                            (Event.custom "keydown"
                                (Encode.object
                                    [ ( "key", Encode.string "Enter" )
                                    , ( "metaKey", Encode.bool True )
                                    , ( "isComposing", Encode.bool False )
                                    , ( "keyCode", Encode.int 229 )
                                    ]
                                )
                            )
                        |> Event.expect Main.NoOp
            , test "does not send the prompt with plain Enter" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail |> (\baseModel -> { baseModel | instructionDraft = "next" })

                        page =
                            Query.fromHtml (Main.view base)
                    in
                    page
                        |> Query.find [ Selector.id "additional-instruction" ]
                        |> Event.simulate
                            (Event.custom "keydown"
                                (Encode.object
                                    [ ( "key", Encode.string "Enter" )
                                    , ( "metaKey", Encode.bool False )
                                    ]
                                )
                            )
                        |> Event.expect Main.NoOp

            , test "opens a model picker and applies a custom model" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( opened, _ ) =
                            Main.update Main.ToggleModelMenu base

                        page =
                            Query.fromHtml (Main.view opened)

                        ( typed, _ ) =
                            Main.update (Main.ModelDraftChanged "test/selected") opened

                        ( applied, _ ) =
                            Main.update Main.ApplyModel typed
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.id "model-menu" ]
                        , \_ -> page |> Query.has [ Selector.id "model-draft" ]
                        , \_ -> Expect.equal "test/selected" applied.instructionModel
                        , \_ -> Expect.equal False applied.modelMenuOpen
                        ]
                        ()
            ]

        , describe "sidebar toggle"
            [ test "toggles the desktop sidebar without touching task state" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( closed, _ ) =
                            Main.update Main.ToggleSidebar base

                        ( opened, _ ) =
                            Main.update Main.ToggleSidebar closed
                    in
                    Expect.all
                        [ \_ -> Expect.equal True closed.sidebarCollapsed
                        , \_ -> Expect.equal False opened.sidebarCollapsed
                        , \_ -> Expect.equal base.status opened.status
                        , \_ -> Expect.equal base.sessions opened.sessions
                        , \_ -> Expect.equal base.input opened.input
                        ]
                        ()
            , test "toggling while a create request is pending preserves the form state" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        pending =
                            { base
                                | createStatus = Main.CreatePending
                                , createRequest = 7
                            }

                        ( toggled, _ ) =
                            Main.update Main.ToggleSidebar pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal True toggled.sidebarCollapsed
                        , \_ -> Expect.equal base.createPrompt toggled.createPrompt
                        , \_ -> Expect.equal base.createOpen toggled.createOpen
                        , \_ -> Expect.equal 7 toggled.createRequest
                        , \_ -> Expect.equal Main.CreatePending toggled.createStatus
                        ]
                        ()
            , test "shows the toggle expanded state for the open sidebar" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))

                        ( closed, _ ) =
                            Main.update Main.ToggleSidebar (modelWith sampleDetail)

                        closedPage =
                            Query.fromHtml (Main.view closed)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "sidebar-toggle" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-expanded" "true") ]
                        , \_ -> page |> Query.find [ Selector.id "sidebar-toggle" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-controls" "task-sidebar") ]
                        , \_ -> closedPage |> Query.find [ Selector.id "sidebar-toggle" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-expanded" "false") ]
                        ]
                        ()
            , test "opens the mobile sidebar independently of desktop state" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        mobile =
                            { base | isMobile = True }

                        ( opened, _ ) =
                            Main.update Main.ToggleSidebar mobile

                        ( closed, _ ) =
                            Main.update Main.ToggleSidebar opened
                    in
                    Expect.all
                        [ \_ -> Expect.equal False mobile.mobileSidebarOpen
                        , \_ -> Expect.equal True opened.mobileSidebarOpen
                        , \_ -> Expect.equal False closed.mobileSidebarOpen
                        , \_ -> Expect.equal False closed.sidebarCollapsed
                        ]
                        ()
            , test "New task keeps the mobile sidebar state and opens the form" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        mobile =
                            { base | isMobile = True, mobileSidebarOpen = True }

                        ( opened, _ ) =
                            Main.update Main.OpenCreate mobile
                    in
                    Expect.all
                        [ \_ -> Expect.equal True opened.mobileSidebarOpen
                        , \_ -> Expect.equal True opened.createOpen
                        ]
                        ()
            , test "viewport changes do not overwrite the desktop preference" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        closed =
                            { base | sidebarCollapsed = True }

                        ( mobile, _ ) =
                            Main.update (Main.GotViewport 500) closed

                        ( desktop, _ ) =
                            Main.update (Main.GotViewport 1200) mobile
                    in
                    Expect.all
                        [ \_ -> Expect.equal True mobile.isMobile
                        , \_ -> Expect.equal False mobile.mobileSidebarOpen
                        , \_ -> Expect.equal True desktop.sidebarCollapsed
                        , \_ -> Expect.equal False desktop.isMobile
                        ]
                        ()
            ]
        , describe "sidebar navigation"
            [ test "Recent tasks closes the create form and is active" <|
                \_ ->
                    let
                        form =
                            modelForCreate "do work"

                        base =
                            { form | sessions = [ sampleSummary ] }

                        ( recent, _ ) =
                            Main.update Main.ShowRecentTasks base

                        page =
                            Query.fromHtml (Main.view recent)
                    in
                    Expect.all
                        [ \_ -> Expect.equal False recent.createOpen
                        , \_ -> Expect.equal True recent.recentOpen
                        , \_ -> Expect.equal Main.CreateIdle recent.createStatus
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Query.has [ Selector.class "active" ]
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-current" "page") ]
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks-heading" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-label" "Tasks") ]
                        , \_ -> page |> Query.find [ Selector.id "new-task" ] |> Query.hasNot [ Selector.class "active" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.class "session-list" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.hasNot [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.hasNot [ Selector.class "topbar-title" ]
                        ]
                        ()
            , test "Recent tasks lists tasks from different repositories together" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        demoSummary =
                            pollSummary "task-demo" "2026-01-01T00:00:00Z" "succeeded"

                        otherSummary =
                            pollSummary "task-other" "2026-01-01T00:00:00Z" "succeeded"

                        demo =
                            { demoSummary | repository = Just "demo" }

                        other =
                            { otherSummary | repository = Just "other" }

                        general =
                            pollSummary "task-general" "2026-01-01T00:00:00Z" "succeeded"

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | sessions = [ demo, other, general ]
                                        , recentOpen = True
                                    }
                                )
                    in
                    Expect.all
                        [ \_ ->
                            page
                                |> Query.find [ Selector.class "session-list" ]
                                |> Query.findAll [ Selector.class "session-link" ]
                                |> Query.count (Expect.equal 3)
                        , \_ ->
                            page
                                |> Query.find [ Selector.class "sidebar-preview" ]
                                |> Query.hasNot [ Selector.text "Projects" ]
                        , \_ ->
                            page
                                |> Query.findAll [ Selector.class "project-item" ]
                                |> Query.count (Expect.equal 0)
                        ]
                        ()
            , test "sidebar owns the toggle and there is no top header" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                    in
                    Expect.all
                        [ \_ -> page |> Query.hasNot [ Selector.class "app-header" ]
                        , \_ -> page |> Query.find [ Selector.id "task-sidebar" ] |> Query.find [ Selector.class "sidebar-controls" ] |> Query.has [ Selector.id "sidebar-toggle" ]
                        , \_ -> page |> Query.find [ Selector.id "sidebar-toggle" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-controls" "task-sidebar") ]
                        ]
                        ()
            , test "collapsed rail keeps navigation available" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        collapsed =
                            { base | sidebarCollapsed = True }

                        page =
                            Query.fromHtml (Main.view collapsed)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.class "page" ] |> Query.has [ Selector.class "sidebar-collapsed" ]
                        , \_ -> page |> Query.has [ Selector.id "new-task" ]
                        , \_ -> page |> Query.has [ Selector.id "recent-tasks" ]
                        , \_ -> page |> Query.hasNot [ Selector.id "task-lookup" ]
                        ]
                        ()
            , test "collapsed rail switches content without expanding" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        collapsed =
                            { base | sidebarCollapsed = True }

                        ( creating, _ ) =
                            Main.update Main.OpenCreate collapsed

                        ( recent, _ ) =
                            Main.update Main.ShowRecentTasks collapsed
                    in
                    Expect.all
                        [ \_ -> Expect.equal True creating.sidebarCollapsed
                        , \_ -> Expect.equal True creating.createOpen
                        , \_ -> Expect.equal True recent.sidebarCollapsed
                        , \_ -> Expect.equal True recent.recentOpen
                        , \_ -> Query.fromHtml (Main.view creating) |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.id "create-prompt" ]
                        , \_ -> Query.fromHtml (Main.view recent) |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.class "sessions" ]
                        ]
                        ()
            , test "expanded nav switches content without collapsing" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( recent, _ ) =
                            Main.update Main.ShowRecentTasks base

                        ( creating, _ ) =
                            Main.update Main.OpenCreate recent
                    in
                    Expect.all
                        [ \_ -> Expect.equal False recent.sidebarCollapsed
                        , \_ -> Expect.equal False creating.sidebarCollapsed
                        , \_ -> Expect.equal True creating.createOpen
                        ]
                        ()
            , test "preview selection opens the task detail without changing sidebar state" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        withPreview =
                            { base
                                | sessions = [ pollSummary "task-preview" "2026-01-01T00:00:00Z" "queued" ]
                            }

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-preview") withPreview
                    in
                    case selected.status of
                        Main.Loading "task-preview" _ ->
                            Expect.equal withPreview.sidebarCollapsed selected.sidebarCollapsed
                        _ ->
                            Expect.fail "preview selection did not load the task"
            , test "collapsed rail keeps accessible names for icon-only controls" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        collapsed =
                            { base | sidebarCollapsed = True }

                        page =
                            Query.fromHtml (Main.view collapsed)
                    in
                    page
                        |> Query.find [ Selector.id "recent-tasks" ]
                        |> Query.has [ Selector.attribute (Attributes.attribute "aria-label" "Tasks") ]
            , test "Escape and the backdrop close the mobile drawer" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        mobile =
                            { base | isMobile = True, mobileSidebarOpen = True }

                        ( escaped, _ ) =
                            Main.update (Main.KeyDown "Escape") mobile

                        ( clicked, _ ) =
                            Main.update Main.CloseMobileSidebar mobile
                    in
                    Expect.all
                        [ \_ -> Expect.equal False escaped.mobileSidebarOpen
                        , \_ -> Expect.equal False clicked.mobileSidebarOpen
                        ]
                        ()
            , test "mobile expanded drawer covers and inerts the detail pane" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        mobile =
                            { base | isMobile = True, mobileSidebarOpen = True }

                        page =
                            Query.fromHtml (Main.view mobile)
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.class "sidebar-backdrop" ]
                        , \_ -> page |> Query.find [ Selector.id "detail-pane" ] |> Query.has [ Selector.attribute (Attributes.attribute "inert" "") ]
                        ]
                        ()
            , test "mobile rail is present while collapsed" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        mobile =
                            { base | isMobile = True, mobileSidebarOpen = False }

                        page =
                            Query.fromHtml (Main.view mobile)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.class "page" ] |> Query.has [ Selector.class "sidebar-collapsed" ]
                        , \_ -> page |> Query.has [ Selector.id "new-task" ]
                        , \_ -> page |> Query.has [ Selector.id "recent-tasks" ]
                        ]
                        ()
            , test "navigation buttons emit their selection messages" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        collapsed =
                            { base | sidebarCollapsed = True }

                        page =
                            Query.fromHtml (Main.view collapsed)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "new-task" ] |> Event.simulate Event.click |> Event.expect Main.OpenCreate
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Event.simulate Event.click |> Event.expect Main.ShowRecentTasks
                        ]
                        ()
            , test "Task ID lookup is ignored while a create request is pending" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        pending =
                            { base | createStatus = Main.CreatePending }

                        ( afterLookup, _ ) =
                            Main.update Main.ShowLookup pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal False afterLookup.lookupOpen
                        , \_ -> Expect.equal Main.CreatePending afterLookup.createStatus
                        ]
                        ()
            , test "a delayed detail response does not leave the lookup pane" <|
                \_ ->
                    let
                        initial =
                            modelWith sampleDetail

                        base =
                            { initial
                                | status = Main.Loading "task-example" 1
                                , lookupOpen = True
                            }

                        ( loaded, _ ) =
                            Main.update (Main.GotSession 1 "task-example" (Ok sampleDetail)) base
                    in
                    Expect.all
                        [ \_ -> Expect.equal True loaded.lookupOpen
                        , \_ -> case loaded.status of
                                    Main.Loaded _ -> Expect.pass
                                    _ -> Expect.fail "detail response was not applied"
                        ]
                        ()
            , test "detail focus is limited to the detail pane" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (Main.shouldFocusTaskDetail base)
                        , \_ -> Expect.equal False (Main.shouldFocusTaskDetail { base | createOpen = True })
                        , \_ -> Expect.equal False (Main.shouldFocusTaskDetail { base | recentOpen = True })
                        , \_ -> Expect.equal False (Main.shouldFocusTaskDetail { base | lookupOpen = True })
                        ]
                        ()
            , test "preview selection emits SelectSession" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        withPreview =
                            { base
                                | sessions = [ pollSummary "task-preview" "2026-01-01T00:00:00Z" "queued" ]
                            }
                    in
                    Query.fromHtml (Main.view withPreview)
                        |> Query.find [ Selector.class "preview-item" ]
                        |> Event.simulate Event.click
                        |> Event.expect (Main.SelectSession "task-preview")
            , test "sidebar preview shows state dot, time, and current selection without state text" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        withPreview =
                            { base
                                | timeZone = Just Time.utc
                                , sessions = [ pollSummary "task-example" "2026-01-01T00:00:00Z" "running" ]
                            }

                        item =
                            Query.fromHtml (Main.view withPreview)
                                |> Query.find [ Selector.class "preview-item" ]
                    in
                    Expect.all
                        [ \_ ->
                            item
                                |> Query.has
                                    [ Selector.class "active"
                                    , Selector.attribute (Attributes.attribute "aria-current" "true")
                                    ]
                        , \_ ->
                            item
                                |> Query.find [ Selector.class "preview-state" ]
                                |> Query.has
                                    [ Selector.class "task-state-dot"
                                    , Selector.class "state-running"
                                    , Selector.attribute (Attributes.attribute "role" "img")
                                    , Selector.attribute (Attributes.attribute "aria-label" "Running")
                                    ]
                        , \_ ->
                            item
                                |> Query.hasNot [ Selector.text "Running" ]
                        , \_ ->
                            item
                                |> Query.find [ Selector.class "preview-time" ]
                                |> Query.has [ Selector.text "2026-01-01 00:00" ]
                        ]
                        ()
            , test "sidebar preview does not mark the loaded task current in other views" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        withPreview =
                            { base
                                | sessions = [ pollSummary "task-example" "2026-01-01T00:00:00Z" "running" ]
                            }

                        ( recent, _ ) =
                            Main.update Main.ShowRecentTasks withPreview

                        ( lookup, _ ) =
                            Main.update Main.ShowLookup withPreview

                        itemOf model =
                            Query.fromHtml (Main.view model)
                                |> Query.find [ Selector.class "preview-item" ]
                    in
                    Expect.all
                        [ \_ ->
                            itemOf recent
                                |> Query.hasNot [ Selector.class "active" ]
                        , \_ ->
                            itemOf recent
                                |> Query.has [ Selector.attribute (Attributes.attribute "aria-current" "false") ]
                        , \_ ->
                            itemOf lookup
                                |> Query.hasNot [ Selector.class "active" ]
                        ]
                        ()
            , test "icon-only navigation keeps accessible names" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        collapsed =
                            { base | sidebarCollapsed = True }

                        page =
                            Query.fromHtml (Main.view collapsed)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "new-task" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-label" "New task") ]
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-label" "Tasks") ]
                        , \_ -> page |> Query.find [ Selector.id "sidebar-toggle" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-label" "Expand sidebar") ]
                        ]
                        ()
            , test "expanded sidebar previews at most four tasks" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        previews =
                            List.map (\n -> pollSummary ("task-" ++ String.fromInt n) "2026-01-01T00:00:00Z" "queued") (List.range 1 6)

                        page =
                            Query.fromHtml (Main.view { base | sessions = previews })
                    in
                    page
                        |> Query.find [ Selector.class "sidebar-preview" ]
                        |> Query.findAll [ Selector.class "preview-item" ]
                        |> Query.count (Expect.equal 4)
            , test "topbar search button opens the task search pane" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))

                        ( opened, _ ) =
                            Main.update Main.ShowLookup (modelWith sampleDetail)

                        openedPage =
                            Query.fromHtml (Main.view opened)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "topbar-lookup" ] |> Event.simulate Event.click |> Event.expect Main.ShowLookup
                        , \_ -> openedPage |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.id "task-id" ]
                        ]
                        ()
            , test "topbar search loads a task by ID" <|
                \_ ->
                    let
                        ( opened, _ ) =
                            Main.update Main.ShowLookup (modelWith sampleDetail)

                        openedPage =
                            Query.fromHtml (Main.view opened)

                        ( typed, _ ) =
                            Main.update (Main.InputChanged "task-example") opened

                        typedPage =
                            Query.fromHtml (Main.view typed)

                        ( loading, _ ) =
                            Main.update Main.Load typed
                    in
                    Expect.all
                        [ \_ ->
                            openedPage
                                |> Query.find [ Selector.id "task-id" ]
                                |> Event.simulate (Event.input "task-example")
                                |> Event.expect (Main.InputChanged "task-example")
                        , \_ ->
                            typedPage
                                |> Query.find [ Selector.class "lookup-row" ]
                                |> Query.find [ Selector.tag "button" ]
                                |> Event.simulate Event.click
                                |> Event.expect Main.Load
                        , \_ ->
                            case loading.status of
                                Main.Loading taskId _ ->
                                    Expect.equal "task-example" taskId

                                _ ->
                                    Expect.fail "search did not start loading the task"
                        ]
                        ()
            , test "Task ID lookup opens in the detail pane" <|
                \_ ->
                    let
                        ( opened, _ ) =
                            Main.update Main.ShowLookup (modelWith sampleDetail)

                        page =
                            Query.fromHtml (Main.view opened)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True opened.lookupOpen
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.id "task-id" ]
                        , \_ -> page |> Query.hasNot [ Selector.class "topbar-title" ]
                        ]
                        ()
            , test "detail view has no current navigation item" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "new-task" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-current" "false") ]
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-current" "false") ]
                        ]
                        ()
            , test "Recent tasks preserves the pagination cursor" <|
                \_ ->
                    let
                        initial =
                            modelWith sampleDetail

                        base =
                            { initial | nextCursor = Just "next-page", recentOpen = False }

                        ( recent, _ ) =
                            Main.update Main.ShowRecentTasks base
                    in
                    Expect.equal (Just "next-page") recent.nextCursor
            , test "repeated New task clicks keep the Recent tasks return target" <|
                \_ ->
                    let
                        initial =
                            modelWith sampleDetail

                        base =
                            { initial | recentOpen = True }

                        ( once, _ ) =
                            Main.update Main.OpenCreate base

                        ( twice, _ ) =
                            Main.update Main.OpenCreate once

                        ( closed, _ ) =
                            Main.update Main.CloseCreate twice
                    in
                    Expect.equal True closed.recentOpen
            , test "empty Recent tasks offers a New task action" <|
                \_ ->
                    let
                        initial =
                            modelWith sampleDetail

                        base =
                            { initial | sessions = [], sessionsStatus = Main.SessionsReady, recentOpen = True }

                        page =
                            Query.fromHtml (Main.view base)

                        detail =
                            page |> Query.find [ Selector.class "detail" ]
                    in
                    Expect.all
                        [ \_ -> detail |> Query.has [ Selector.text "No tasks recorded." ]
                        , \_ -> detail |> Query.has [ Selector.text "New task" ]
                        ]
                        ()
            , test "New task marks the navigation item active" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( opened, _ ) =
                            Main.update Main.OpenCreate base

                        page =
                            Query.fromHtml (Main.view opened)
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.id "new-task" ] |> Query.has [ Selector.class "active" ]
                        , \_ -> page |> Query.find [ Selector.id "new-task" ] |> Query.has [ Selector.attribute (Attributes.attribute "aria-current" "page") ]
                        , \_ -> page |> Query.find [ Selector.id "recent-tasks" ] |> Query.hasNot [ Selector.class "active" ]
                        , \_ -> page |> Query.find [ Selector.class "sidebar" ] |> Query.hasNot [ Selector.class "session-list" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.hasNot [ Selector.class "topbar-title" ]
                        ]
                        ()
            , test "task view does not show a repository group title in the topbar" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail
                                | session = { sampleSession | repository = Just "demo" }
                            }

                        page =
                            Query.fromHtml (Main.view (modelWith detail))
                    in
                    page
                        |> Query.hasNot [ Selector.class "topbar-title" ]
            ]
        , describe "new task layout"
            [ test "shows a New task button instead of the form by default" <|
                \_ ->
                    let
                        page =
                            Query.fromHtml (Main.view (modelWith sampleDetail))
                    in
                    Expect.all
                        [ \_ -> page |> Query.find [ Selector.class "sidebar" ] |> Query.has [ Selector.text "New task" ]
                        , \_ -> page |> Query.find [ Selector.class "sidebar" ] |> Query.hasNot [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.hasNot [ Selector.id "create-prompt" ]
                        ]
                        ()
            , test "opens the create form in the detail pane" <|
                \_ ->
                    let
                        ( opened, _ ) =
                            Main.update Main.OpenCreate (modelWith sampleDetail)

                        page =
                            Query.fromHtml (Main.view opened)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True opened.createOpen
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.find [ Selector.class "sidebar" ] |> Query.hasNot [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.text "Cancel" ]
                        ]
                        ()
            , test "ignores session selection while a create request is pending" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        pending =
                            { base | createStatus = Main.CreatePending }

                        ( afterSelect, _ ) =
                            Main.update (Main.SelectSession "task-other") pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal True afterSelect.createOpen
                        , \_ -> Expect.equal Main.CreatePending afterSelect.createStatus
                        , \_ -> Expect.equal pending.status afterSelect.status
                        ]
                        ()
            , test "clears an accepted notice when another session is selected" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        accepted =
                            { base
                                | createStatus = Main.CreateAccepted "task-new"
                                , createOpen = False
                            }

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-other") accepted
                    in
                    Expect.equal Main.CreateIdle selected.createStatus
            , test "ignores New task while a create request is pending" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        pending =
                            { base | createStatus = Main.CreatePending, createOpen = False }

                        ( afterOpen, _ ) =
                            Main.update Main.OpenCreate pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal False afterOpen.createOpen
                        , \_ -> Expect.equal Main.CreatePending afterOpen.createStatus
                        ]
                        ()
            , test "closes the create form back to the task detail" <|
                \_ ->
                    let
                        ( opened, _ ) =
                            Main.update Main.OpenCreate (modelWith sampleDetail)

                        ( closed, _ ) =
                            Main.update Main.CloseCreate opened

                        page =
                            Query.fromHtml (Main.view closed)
                    in
                    Expect.all
                        [ \_ -> Expect.equal False closed.createOpen
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.hasNot [ Selector.id "create-prompt" ]
                        , \_ -> page |> Query.find [ Selector.class "detail" ] |> Query.has [ Selector.text "Load logs" ]
                        ]
                        ()
            ]
        , describe "task creation"
            [ test "rejects an empty prompt before review" <|
                \_ ->
                    let
                        base =
                            modelForCreate ""

                        ( failed, _ ) =
                            Main.update Main.ReviewCreate base
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreateFailed Api.InvalidTaskRequest) failed.createStatus
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot create task" ]
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "The task request was rejected. Check the prompt, repository, model, and resources." ]
                        ]
                        ()
            , test "ignores ReviewCreate while a create request is pending or closed" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        pending =
                            { base | createStatus = Main.CreatePending }

                        closed =
                            { base | createOpen = False }

                        ( afterPending, _ ) =
                            Main.update Main.ReviewCreate pending

                        ( afterClosed, _ ) =
                            Main.update Main.ReviewCreate closed
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreatePending) afterPending.createStatus
                        , \_ -> Expect.equal True afterPending.createOpen
                        , \_ -> Expect.equal Main.CreateIdle afterClosed.createStatus
                        , \_ -> Expect.equal False afterClosed.createOpen
                        ]
                        ()
            , test "shows the timeout override and states unapplied resource limits" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        page =
                            Query.fromHtml (Main.view { base | createOpen = True })
                    in
                    Expect.all
                        [ \_ -> page |> Query.has [ Selector.id "create-timeout" ]
                        , \_ -> page |> Query.hasNot [ Selector.id "create-cpu" ]
                        , \_ -> page |> Query.hasNot [ Selector.id "create-memory" ]
                        , \_ -> page |> Query.has [ Selector.text "Enter 1-86400 seconds, or leave blank for the server default." ]
                        , \_ -> page |> Query.has [ Selector.text "CPU and memory overrides are not applied by the runner." ]
                        ]
                        ()
            , test "rejects an invalid resource before review" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( failed, _ ) =
                            Main.update Main.ReviewCreate { base | createTimeout = "0" }
                    in
                    Expect.equal (Main.CreateFailed Api.InvalidTaskRequest) failed.createStatus
            , test "rejects out-of-range and non-integer resource values" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        rejected value =
                            Main.update Main.ReviewCreate { base | createTimeout = value }
                                |> Tuple.first
                                |> .createStatus
                                |> (==) (Main.CreateFailed Api.InvalidTaskRequest)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (rejected "86401")
                        , \_ -> Expect.equal True (rejected "1.5")
                        , \_ -> Expect.equal True (rejected "-1")
                        , \_ -> Expect.equal False (rejected "86400")
                        , \_ -> Expect.equal False (rejected "1")
                        , \_ -> Expect.equal False (rejected "   ")
                        ]
                        ()
            , test "accepts boundary timeout values into review" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        reviewed value =
                            Main.update Main.ReviewCreate { base | createTimeout = value }
                                |> Tuple.first
                                |> .createStatus
                                |> (==) Main.CreateReview
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (reviewed "1")
                        , \_ -> Expect.equal True (reviewed "86400")
                        , \_ -> Expect.equal True (reviewed "   ")
                        ]
                        ()
            , test "clearing the timeout after review removes resources" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate { base | createTimeout = "600" }

                        ( editing, _ ) =
                            Main.update (Main.CreateTimeoutChanged "") reviewing

                        ( rereviewing, _ ) =
                            Main.update Main.ReviewCreate editing

                        ( _, request ) =
                            Main.confirmCreate rereviewing
                    in
                    Expect.equal
                        (Just { prompt = "do work", repository = Nothing, model = Nothing, resources = Nothing, attachments = [] })
                        request
            , test "reviews resource overrides" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate
                                { base | createTimeout = "600" }

                        ( _, request ) =
                            Main.confirmCreate reviewing
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateReview reviewing.createStatus
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.text "600" ]
                        , \_ ->
                            Expect.equal
                                (Just
                                    { prompt = "do work"
                                    , repository = Nothing
                                    , model = Nothing
                                    , resources =
                                        Just
                                            { cpu = Nothing
                                            , memoryMiB = Nothing
                                            , timeoutSeconds = Just 600
                                            }
                                    , attachments = []
                                    }
                                )
                                request
                        ]
                        ()
            , test "reviews the payload with server defaults for blanks" <|
                \_ ->
                    let
                        base =
                            modelForCreateWithModel "do work" "demo/model"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateReview reviewing.createStatus
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.text "do work" ]
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.text "server default" ]
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.text "demo/model" ]
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.class "preformatted" ]
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.has [ Selector.text "Create task" ]
                        , \_ -> Query.fromHtml (Main.view reviewing) |> Query.hasNot [ Selector.text "Review task" ]
                        ]
                        ()
            , test "editing after review replaces the timeout" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate { base | createTimeout = "600" }

                        ( editing, _ ) =
                            Main.update (Main.CreateTimeoutChanged "700") reviewing

                        ( rereviewing, _ ) =
                            Main.update Main.ReviewCreate editing

                        ( _, request ) =
                            Main.confirmCreate rereviewing
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateIdle editing.createStatus
                        , \_ -> Expect.equal "700" editing.createTimeout
                        , \_ -> Expect.equal Main.CreateReview rereviewing.createStatus
                        , \_ ->
                            Expect.equal
                                (Just
                                    { prompt = "do work"
                                    , repository = Nothing
                                    , model = Nothing
                                    , resources = Just { cpu = Nothing, memoryMiB = Nothing, timeoutSeconds = Just 700 }
                                    , attachments = []
                                    }
                                )
                                request
                        ]
                        ()
            , test "editing returns to the form instead of the stale review" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( editing, _ ) =
                            Main.update (Main.CreatePromptChanged "new work") reviewing
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateIdle editing.createStatus
                        , \_ -> Expect.equal "new work" editing.createPrompt
                        , \_ -> Query.fromHtml (Main.view editing) |> Query.has [ Selector.text "Start task" ]
                        ]
                        ()
            , test "only a reviewed form produces a creation request" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, reviewedRequest ) =
                            Main.confirmCreate reviewing

                        ( _, pendingRequest ) =
                            Main.confirmCreate pending

                        ( _, idleRequest ) =
                            Main.confirmCreate base

                        ( unknown, _ ) =
                            Main.update (Main.GotCreate 1 (Err Api.BackendUnavailable)) pending

                        ( _, unknownRequest ) =
                            Main.confirmCreate unknown

                        ( accepted, _ ) =
                            Main.update (Main.GotCreate 1 (Ok { taskId = "task-new" })) pending

                        ( _, acceptedRequest ) =
                            Main.confirmCreate accepted
                    in
                    Expect.all
                        [ \_ ->
                            Expect.equal
                                (Just { prompt = "do work", repository = Nothing, model = Nothing, resources = Nothing, attachments = [] })
                                reviewedRequest
                        , \_ -> Expect.equal (base.createRequest + 1) pending.createRequest
                        , \_ -> Expect.equal Nothing pendingRequest
                        , \_ -> Expect.equal Nothing idleRequest
                        , \_ -> Expect.equal Nothing unknownRequest
                        , \_ -> Expect.equal Nothing acceptedRequest
                        ]
                        ()
            , test "does not submit twice while creation is pending" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( afterAgain, _ ) =
                            Main.update Main.ConfirmCreate pending

                        ( stale, _ ) =
                            Main.update (Main.GotCreate 0 (Ok { taskId = "task-other" })) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreatePending pending.createStatus
                        , \_ -> Expect.equal pending.createRequest afterAgain.createRequest
                        , \_ -> Expect.equal pending.createRequest stale.createRequest
                        , \_ -> Query.fromHtml (Main.view pending) |> Query.has [ Selector.text "Creating task..." ]
                        , \_ -> Query.fromHtml (Main.view pending) |> Query.hasNot [ Selector.text "Review task" ]
                        ]
                        ()
            , test "accepts the task ID and starts loading its detail" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        baseWithTimeout =
                            { base | createTimeout = "600" }

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate baseWithTimeout

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( accepted, _ ) =
                            Main.update (Main.GotCreate 1 (Ok { taskId = "task-new" })) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreateAccepted "task-new") accepted.createStatus
                        , \_ -> Expect.equal "" accepted.createTimeout
                        , \_ ->
                            case accepted.status of
                                Main.Loading "task-new" _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "the accepted task was not loaded"
                        , \_ -> Query.fromHtml (Main.view accepted) |> Query.has [ Selector.text "Task accepted: task-new" ]
                        ]
                        ()
            , test "hides the accepted notice after the task detail loads" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        accepted =
                            { base
                                | status = Main.Loaded sampleDetail
                                , createStatus = Main.CreateAccepted "task-new"
                                , createOpen = False
                            }
                    in
                    Query.fromHtml (Main.view accepted)
                        |> Query.hasNot [ Selector.text "Task accepted: task-new" ]
            , test "keeps the accepted task when its detail load fails" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( accepted, _ ) =
                            Main.update (Main.GotCreate 1 (Ok { taskId = "task-new" })) pending

                        ( detailFailed, _ ) =
                            Main.update (Main.GotSession 1 "task-new" (Err Api.TaskNotFound)) accepted
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreateAccepted "task-new") detailFailed.createStatus
                        , \_ -> Expect.equal pending.createRequest detailFailed.createRequest
                        , \_ -> Query.fromHtml (Main.view detailFailed) |> Query.has [ Selector.text "Task accepted: task-new" ]
                        , \_ -> Query.fromHtml (Main.view detailFailed) |> Query.has [ Selector.text "Cannot load task" ]
                        , \_ -> Query.fromHtml (Main.view detailFailed) |> Query.has [ Selector.text "Load task" ]
                        ]
                        ()
            , test "marks a lost creation response as unknown without retrying" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( unknown, _ ) =
                            Main.update (Main.GotCreate 1 (Err Api.BackendUnavailable)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateUnknown unknown.createStatus
                        , \_ -> Expect.equal pending.createRequest unknown.createRequest
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Task acceptance unknown" ]
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.hasNot [ Selector.text "Review task" ]
                        , \_ -> Expect.equal unknown.createRequest (Tuple.first (Main.update Main.ConfirmCreate unknown)).createRequest
                        , \_ -> Expect.equal Main.CreateUnknown (Tuple.first (Main.update Main.ConfirmCreate unknown)).createStatus
                        ]
                        ()
            , test "treats a 5xx creation response as unknown" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( unknown, _ ) =
                            Main.update (Main.GotCreate 1 (Err (Api.BackendError 500))) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreateUnknown unknown.createStatus
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Task acceptance unknown" ]
                        ]
                        ()
            , test "shows a validation failure and allows editing" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        ( reviewing, _ ) =
                            Main.update Main.ReviewCreate base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCreate reviewing

                        ( failed, _ ) =
                            Main.update (Main.GotCreate 1 (Err Api.InvalidTaskRequest)) pending

                        ( editing, _ ) =
                            Main.update Main.EditCreate failed
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreateFailed Api.InvalidTaskRequest) failed.createStatus
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot create task" ]
                        , \_ -> Expect.equal Main.CreateIdle editing.createStatus
                        , \_ -> Query.fromHtml (Main.view editing) |> Query.has [ Selector.text "Start task" ]
                        ]
                        ()
            , test "starts a task directly from the single-screen create form" <|
                \_ ->
                    let
                        base =
                            modelForCreate "do work"

                        page =
                            Query.fromHtml (Main.view base)

                        ( pending, _ ) =
                            Main.update Main.SubmitCreate base
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CreatePending pending.createStatus
                        , \_ -> Expect.equal (base.createRequest + 1) pending.createRequest
                        , \_ -> page |> Query.find [ Selector.id "create-prompt" ] |> Event.simulate (Event.input "do work") |> Event.expect (Main.CreatePromptChanged "do work")
                        , \_ -> page |> Query.find [ Selector.class "create-submit" ] |> Event.simulate Event.click |> Event.expect Main.SubmitCreate
                        , \_ -> page |> Query.has [ Selector.tag "details" ]
                        ]
                        ()
            , test "rejects an empty prompt from the single-screen create form" <|
                \_ ->
                    let
                        base =
                            modelForCreate ""

                        ( failed, _ ) =
                            Main.update Main.SubmitCreate base
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CreateFailed Api.InvalidTaskRequest) failed.createStatus
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot create task" ]
                        ]
                        ()
            ]
        , describe "resume"
            [ test "preserves newer detail when a resume acknowledgement arrives late" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( selected, _ ) =
                            Main.update (Main.SelectSession "task-example") pending

                        ( newerDetail, _ ) =
                            Main.update (Main.GotSession 1 "task-example" (Ok resumedThree)) selected

                        ( acknowledged, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Ok resumeAcknowledgement)) newerDetail
                    in
                    Expect.all
                        [ \_ ->
                            case acknowledged.status of
                                Main.Loaded detail ->
                                    Expect.equal ( "running", Just "attempt-three" )
                                        ( detail.session.state, Api.currentAttempt detail |> Maybe.map .attemptId )

                                _ ->
                                    Expect.fail "the newer detail was lost"
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor acknowledged "task-example")
                        ]
                        ()
            , test "resolves an unknown resume when polling already shows a newer attempt" <|
                \_ ->
                    let
                        base =
                            modelWith resumedThree

                        model =
                            { base
                                | resumeTokens = Dict.fromList [ ( "task-example", 1 ) ]
                                , resumeStatuses = Dict.fromList [ ( "task-example", Main.ResumePending "attempt-two" ) ]
                            }

                        ( unknown, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.BackendUnavailable)) model
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor unknown "task-example")
                        , \_ ->
                            case unknown.status of
                                Main.Loaded detail ->
                                    Expect.equal (Just "attempt-three") (Api.currentAttempt detail |> Maybe.map .attemptId)

                                _ ->
                                    Expect.fail "the newer detail was lost"
                        ]
                        ()
            , test "does not reset a newer attempt's workspace on a late resume acknowledgement" <|
                \_ ->
                    let
                        base =
                            modelWith resumedThree

                        model =
                            { base
                                | resumeTokens = Dict.fromList [ ( "task-example", 1 ) ]
                                , resumeStatuses = Dict.fromList [ ( "task-example", Main.ResumePending "attempt-two" ) ]
                                , workspaceTaskId = Just "task-example"
                                , workspaceStatus = Main.WorkspaceReady
                                , selectedFilePath = Just "README.md"
                                , fileContent = "edited"
                                , fileBaseline = "old"
                                , fileStatus = Main.FileReady
                            }

                        ( acknowledged, _ ) =
                            Main.update
                                (Main.GotResume 1 "task-example" (Ok { resumeAcknowledgement | attemptId = "attempt-two" }))
                                model
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.WorkspaceReady acknowledged.workspaceStatus
                        , \_ -> Expect.equal "edited" acknowledged.fileContent
                        , \_ -> Expect.equal Main.FileReady acknowledged.fileStatus
                        , \_ ->
                            case acknowledged.status of
                                Main.Loaded detail ->
                                    Expect.equal (Just "attempt-three") (Api.currentAttempt detail |> Maybe.map .attemptId)

                                _ ->
                                    Expect.fail "the newer detail was lost"
                        ]
                        ()
            , test "keeps the instruction unknown warning when another attempt appears" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | refreshRequest = 1
                                , instructionTaskId = Just "task-example"
                                , instructionStatus = Main.InstructionUnknown "attempt-two"
                            }

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok resumedThree)) model
                    in
                    Expect.equal (Main.InstructionUnknown "attempt-two") refreshed.instructionStatus
            , test "clears a pending resume when another attempt replaces the displayed one" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | refreshRequest = 1
                                , resumeTokens = Dict.fromList [ ( "task-example", 1 ) ]
                                , resumeStatuses = Dict.fromList [ ( "task-example", Main.ResumePending "attempt-two" ) ]
                            }

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok resumedThree)) model
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor refreshed "task-example")
                        , \_ -> Expect.equal Nothing (Dict.get "task-example" refreshed.resumeTokens)
                        ]
                        ()
            , test "resets cancellation tracking when resume adds an attempt" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirmingCancel, _ ) =
                            Main.update Main.CancelTask base

                        ( pendingCancel, _ ) =
                            Main.update Main.ConfirmCancel confirmingCancel

                        ( acknowledgedCancel, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) pendingCancel

                        ( cancelled, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok cancelledAttemptDetail)) acknowledgedCancel

                        ( confirmingResume, _ ) =
                            Main.update Main.ResumeTask cancelled

                        ( pendingResume, _ ) =
                            Main.update Main.ConfirmResume confirmingResume

                        ( acknowledgedResume, _ ) =
                            Main.update
                                (Main.GotResume 1 "task-example" (Ok { resumeAcknowledgement | attemptId = "attempt-two" }))
                                pendingResume

                        ( runningAgain, _ ) =
                            Main.update (Main.GotRefresh 4 "task-example" (Ok resumedAttempt)) acknowledgedResume
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelRequested cancelled.cancelStatus
                        , \_ -> Expect.equal Main.CancelIdle acknowledgedResume.cancelStatus
                        , \_ -> Query.fromHtml (Main.view runningAgain) |> Query.has [ Selector.text "Cancel task" ]
                        , \_ -> Query.fromHtml (Main.view runningAgain) |> Query.hasNot [ Selector.text "Cancellation accepted" ]
                        ]
                        ()
            , test "does not offer resume for running or interrupted tasks" <|
                \_ ->
                    let
                        running =
                            modelWith runningDetail

                        interrupted =
                            modelWith { sampleDetail | session = { sampleSession | state = "interrupted" } }
                    in
                    Expect.all
                        [ \_ -> Query.fromHtml (Main.view running) |> Query.hasNot [ Selector.text "Resume task" ]
                        , \_ -> Query.fromHtml (Main.view interrupted) |> Query.hasNot [ Selector.text "Resume task" ]
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor (Tuple.first (Main.update Main.ResumeTask interrupted)) "task-example")
                        ]
                        ()
            , test "requires confirmation before starting a new attempt" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.ResumeConfirming (Main.resumeStatusFor confirming "task-example")
                        , \_ -> Query.fromHtml (Main.view base) |> Query.has [ Selector.text "Resume task" ]
                        , \_ -> Query.fromHtml (Main.view confirming) |> Query.has [ Selector.text "Resume" ]
                        , \_ -> Query.fromHtml (Main.view confirming) |> Query.has [ Selector.text "Keep finished" ]
                        ]
                        ()
            , test "ignores duplicate resume actions while a request is pending" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( afterStartAgain, _ ) =
                            Main.update Main.ResumeTask pending

                        ( afterDismiss, _ ) =
                            Main.update Main.DismissResume pending

                        ( afterRefresh, _ ) =
                            Main.update Main.RefreshSession pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumePending "attempt-two") (Main.resumeStatusFor pending "task-example")
                        , \_ -> Expect.equal (Main.ResumePending "attempt-two") (Main.resumeStatusFor afterStartAgain "task-example")
                        , \_ -> Expect.equal (Main.ResumePending "attempt-two") (Main.resumeStatusFor afterDismiss "task-example")
                        , \_ -> Expect.equal False afterRefresh.refreshing
                        , \_ -> Expect.equal pending.refreshRequest afterRefresh.refreshRequest
                        ]
                        ()
            , test "applies the acknowledgement, appends the attempt, and refreshes" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Ok resumeAcknowledgement)) pending

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok resumedThree)) acknowledged
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeRequested "attempt-three") (Main.resumeStatusFor acknowledged "task-example")
                        , \_ -> Expect.equal True acknowledged.refreshing
                        , \_ ->
                            case acknowledged.status of
                                Main.Loaded detail ->
                                    Expect.equal ( "queued", Just "attempt-three" )
                                        ( detail.session.state, Api.currentAttempt detail |> Maybe.map .attemptId )

                                _ ->
                                    Expect.fail "the task detail was lost"
                        , \_ -> Query.fromHtml (Main.view acknowledged) |> Query.has [ Selector.text "Resume accepted for attempt-three" ]
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor refreshed "task-example")
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Resume accepted" ]
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Resume task" ]
                        ]
                        ()
            , test "keeps the resume guard when a refresh still shows the old attempt" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Ok resumeAcknowledgement)) pending

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok sampleDetail)) acknowledged
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeRequested "attempt-three") (Main.resumeStatusFor refreshed "task-example")
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.has [ Selector.text "Resume accepted for attempt-three" ]
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Resume task" ]
                        ]
                        ()
            , test "maps a 501 to a permanent runner error without a retry" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( failed, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.ResumeUnavailable)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeFailed Api.ResumeUnavailable) (Main.resumeStatusFor failed "task-example")
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot resume task" ]
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "The current runner does not support resume." ]
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.hasNot [ Selector.text "Try again" ]
                        ]
                        ()
            , test "maps a 409 to a visible error and refetches" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( failed, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.TaskNotResumable)) pending

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok sampleDetail)) failed

                        ( retrying, _ ) =
                            Main.update Main.ResumeTask refreshed
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeFailed Api.TaskNotResumable) (Main.resumeStatusFor failed "task-example")
                        , \_ -> Expect.equal True failed.refreshing
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot resume task" ]
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.hasNot [ Selector.text "Try again" ]
                        , \_ -> Expect.equal (Main.ResumeRetryable Api.TaskNotResumable) (Main.resumeStatusFor refreshed "task-example")
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.has [ Selector.text "Try again" ]
                        , \_ -> Expect.equal Main.ResumeConfirming (Main.resumeStatusFor retrying "task-example")
                        , \_ -> Query.fromHtml (Main.view retrying) |> Query.has [ Selector.text "Resume" ]
                        ]
                        ()
            , test "does not re-enable retry when the conflict refetch fails" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( failed, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.TaskNotResumable)) pending

                        ( refreshFailed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Err Api.BackendUnavailable)) failed

                        ( afterRetry, _ ) =
                            Main.update Main.ResumeTask refreshFailed
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeFailed Api.TaskNotResumable) (Main.resumeStatusFor refreshFailed "task-example")
                        , \_ -> Expect.equal False refreshFailed.refreshing
                        , \_ -> Query.fromHtml (Main.view refreshFailed) |> Query.hasNot [ Selector.text "Try again" ]
                        , \_ -> Expect.equal (Main.ResumeFailed Api.TaskNotResumable) (Main.resumeStatusFor afterRetry "task-example")
                        ]
                        ()
            , test "keeps an unknown outcome when a refresh has no current attempt" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( unknown, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.BackendUnavailable)) pending

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession unknown

                        ( missingAttempt, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok { sampleDetail | attempts = [] })) refreshing

                        ( afterRetry, _ ) =
                            Main.update Main.ResumeTask missingAttempt
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor missingAttempt "task-example")
                        , \_ ->
                            case missingAttempt.status of
                                Main.Loaded detail ->
                                    Expect.equal [] (List.map .attemptId detail.attempts)

                                _ ->
                                    Expect.fail "the empty-attempt refresh was ignored"
                        , \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor afterRetry "task-example")
                        , \_ -> Query.fromHtml (Main.view afterRetry) |> Query.has [ Selector.text "Resume outcome unknown" ]
                        ]
                        ()
            , test "treats a mismatched task response as unknown" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( unknown, _ ) =
                            Main.update
                                (Main.GotResume 1
                                    "task-example"
                                    (Ok { resumeAcknowledgement | taskId = "task-other" })
                                )
                                pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor unknown "task-example")
                        , \_ -> Expect.equal False unknown.refreshing
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Resume outcome unknown" ]
                        ]
                        ()
            , test "turns an HTTP 500 into an unknown outcome" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( unknown, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err (Api.BackendError 500))) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor unknown "task-example")
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Resume outcome unknown" ]
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.hasNot [ Selector.text "Resume task" ]
                        ]
                        ()
            , test "turns a lost response into an unknown outcome with only refresh" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( unknown, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Err Api.BackendUnavailable)) pending

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession unknown

                        ( stillUnknown, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok sampleDetail)) refreshing

                        ( refreshingAgain, _ ) =
                            Main.update Main.RefreshSession stillUnknown

                        ( recovered, _ ) =
                            Main.update (Main.GotRefresh 3 "task-example" (Ok resumedThree)) refreshingAgain
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor unknown "task-example")
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Resume outcome unknown" ]
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.has [ Selector.text "Refresh task" ]
                        , \_ -> Query.fromHtml (Main.view unknown) |> Query.hasNot [ Selector.text "Resume task" ]
                        , \_ -> Expect.equal (Main.ResumeUnknown "attempt-two") (Main.resumeStatusFor stillUnknown "task-example")
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor recovered "task-example")
                        ]
                        ()
            , test "retains the pending guard after A to B to A" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") pending

                        ( returned, _ ) =
                            Main.update (Main.SelectSession "task-example") switched

                        ( afterRefresh, _ ) =
                            Main.update Main.RefreshSession returned
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumePending "attempt-two") (Main.resumeStatusFor returned "task-example")
                        , \_ -> Expect.equal False afterRefresh.refreshing
                        , \_ -> Expect.equal returned.refreshRequest afterRefresh.refreshRequest
                        ]
                        ()
            , test "keeps a response for an unselected task in its guard" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") pending

                        ( afterOld, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Ok resumeAcknowledgement)) switched

                        ( returned, _ ) =
                            Main.update (Main.SelectSession "task-example") afterOld

                        ( reconciled, _ ) =
                            Main.update (Main.GotSession returned.nextRequest "task-example" (Ok resumedThree)) returned
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumeRequested "attempt-three") (Main.resumeStatusFor afterOld "task-example")
                        , \_ ->
                            case afterOld.status of
                                Main.Loading "task-other" _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "the stale resume changed the selected task"
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor reconciled "task-example")
                        ]
                        ()
            , test "does not let an older refresh re-enable resume after a newer attempt arrives" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( oldRefresh, _ ) =
                            Main.update Main.RefreshSession base

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask oldRefresh

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotResume 1 "task-example" (Ok resumeAcknowledgement)) pending

                        ( current, _ ) =
                            Main.update (Main.GotRefresh 3 "task-example" (Ok resumedThree)) acknowledged

                        ( afterOld, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok sampleDetail)) current
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor current "task-example")
                        , \_ -> Expect.equal Main.ResumeIdle (Main.resumeStatusFor afterOld "task-example")
                        , \_ ->
                            case afterOld.status of
                                Main.Loaded detail ->
                                    Expect.equal (Just "attempt-three") (Api.currentAttempt detail |> Maybe.map .attemptId)

                                _ ->
                                    Expect.fail "the stale refresh changed the task"
                        , \_ -> Query.fromHtml (Main.view afterOld) |> Query.hasNot [ Selector.text "Resume task" ]
                        ]
                        ()
            , test "does not let a pre-resume refresh hide the pending guard" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession base

                        ( confirming, _ ) =
                            Main.update Main.ResumeTask refreshing

                        ( pending, _ ) =
                            Main.update Main.ConfirmResume confirming

                        ( afterOldRefresh, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok sampleDetail)) pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.ResumePending "attempt-two") (Main.resumeStatusFor afterOldRefresh "task-example")
                        , \_ -> Expect.equal False afterOldRefresh.refreshing
                        ]
                        ()
            ]
        , describe "cancellation"
            [ test "requires confirmation before sending a cancel request" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelConfirming confirming.cancelStatus
                        , \_ -> Query.fromHtml (Main.view confirming) |> Query.has [ Selector.text "Confirm cancel" ]
                        , \_ -> Query.fromHtml (Main.view confirming) |> Query.has [ Selector.text "Keep running" ]
                        ]
                        ()
            , test "ignores duplicate cancellation actions while a request is pending" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( afterCancelAgain, _ ) =
                            Main.update Main.CancelTask pending

                        ( afterDismiss, _ ) =
                            Main.update Main.DismissCancel pending

                        ( afterRefresh, _ ) =
                            Main.update Main.RefreshSession pending
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelPending afterCancelAgain.cancelStatus
                        , \_ -> Expect.equal Main.CancelPending afterDismiss.cancelStatus
                        , \_ -> Expect.equal False afterRefresh.refreshing
                        , \_ -> Expect.equal pending.refreshRequest afterRefresh.refreshRequest
                        ]
                        ()
            , test "resets cancellation tracking when a refresh finds a new attempt" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) pending

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok resumedAttempt)) acknowledged
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelRequested acknowledged.cancelStatus
                        , \_ -> Expect.equal Main.CancelIdle refreshed.cancelStatus
                        , \_ -> Expect.equal (acknowledged.cancelRequest + 1) refreshed.cancelRequest
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.has [ Selector.text "Cancel task" ]
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Cancellation accepted" ]
                        ]
                        ()
            , test "disables refresh while cancellation is pending" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        stateRow =
                            Query.fromHtml (Main.view pending)
                                |> Query.find [ Selector.class "state-row" ]
                    in
                    stateRow
                        |> Query.find [ Selector.tag "button" ]
                        |> Query.has [ Selector.disabled True ]
            , test "applies a cancellation acknowledgement and refreshes the task" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) pending

                        ( completed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok completedRunningAttempt)) acknowledged
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelPending pending.cancelStatus
                        , \_ -> Expect.equal (Main.CancelRequested) acknowledged.cancelStatus
                        , \_ -> Expect.equal True acknowledged.refreshing
                        , \_ ->
                            case acknowledged.status of
                                Main.Loaded detail ->
                                    Expect.equal ( "cancelling", "cancelling" )
                                        ( detail.session.state, (Api.currentAttempt detail |> Maybe.map .state |> Maybe.withDefault "") )

                                _ ->
                                    Expect.fail "the task detail was lost"
                        , \_ -> Query.fromHtml (Main.view acknowledged) |> Query.hasNot [ Selector.text "Confirm cancel" ]
                        , \_ -> Query.fromHtml (Main.view completed) |> Query.has [ Selector.text "Current state: succeeded" ]
                        ]
                        ()
            , test "clears an invalidated refresh after a cancellation failure" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession base

                        ( confirming, _ ) =
                            Main.update Main.CancelTask refreshing

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( failed, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Err Api.BackendUnavailable)) pending

                        stateRow =
                            Query.fromHtml (Main.view failed)
                                |> Query.find [ Selector.class "state-row" ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal False failed.refreshing
                        , \_ -> Expect.equal (Main.CancelFailed Api.BackendUnavailable) failed.cancelStatus
                        , \_ ->
                            stateRow
                                |> Query.find [ Selector.class "refresh-button" ]
                                |> Query.has [ Selector.disabled False ]
                        ]
                        ()
            , test "does not let a pre-cancel refresh hide cancellation feedback" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession base

                        ( confirming, _ ) =
                            Main.update Main.CancelTask refreshing

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( afterOldRefresh, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok sampleDetail)) pending

                        ( failed, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Err Api.TaskNotCancellable)) afterOldRefresh

                        ( afterTerminalRefresh, _ ) =
                            Main.update (Main.GotRefresh 3 "task-example" (Ok completedRunningAttempt)) failed
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelPending afterOldRefresh.cancelStatus
                        , \_ ->
                            case afterOldRefresh.status of
                                Main.Loaded detail ->
                                    Expect.equal "running" detail.session.state

                                _ ->
                                    Expect.fail "the stale refresh changed the detail"
                        , \_ -> Query.fromHtml (Main.view afterTerminalRefresh) |> Query.has [ Selector.text "Cannot cancel task" ]
                        , \_ -> Query.fromHtml (Main.view afterTerminalRefresh) |> Query.hasNot [ Selector.text "Try again" ]
                        ]
                        ()
            , test "shows a non-cancellable response and allows a retry" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( failed, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Err Api.TaskNotCancellable)) pending

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Ok completedRunningAttempt)) failed
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CancelFailed Api.TaskNotCancellable) failed.cancelStatus
                        , \_ -> Expect.equal True failed.refreshing
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Cannot cancel task" ]
                        , \_ -> Query.fromHtml (Main.view failed) |> Query.has [ Selector.text "Try again" ]
                        , \_ ->
                            case refreshed.status of
                                Main.Loaded detail ->
                                    Expect.equal "succeeded" detail.session.state

                                _ ->
                                    Expect.fail "the conflict did not refetch the task"
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.has [ Selector.text "Cannot cancel task" ]
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Try again" ]
                        , \_ -> Query.fromHtml (Main.view refreshed) |> Query.hasNot [ Selector.text "Cancel task" ]
                        ]
                        ()
            , test "ignores a cancellation response after switching tasks" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") pending

                        ( afterOld, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) switched
                    in
                    Expect.all
                        [ \_ ->
                            case afterOld.status of
                                Main.Loading "task-other" _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "the stale cancellation changed the task"
                        , \_ -> Expect.equal Main.CancelIdle afterOld.cancelStatus
                        ]
                        ()
            , test "keeps a newer A cancellation pending after A to B to A" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( firstConfirming, _ ) =
                            Main.update Main.CancelTask base

                        ( firstPending, _ ) =
                            Main.update Main.ConfirmCancel firstConfirming

                        ( switchedB, _ ) =
                            Main.update (Main.SelectSession "task-b") firstPending

                        ( switchedA, _ ) =
                            Main.update (Main.SelectSession "task-example") switchedB

                        loadedA =
                            { switchedA | status = Main.Loaded runningDetail }

                        ( secondConfirming, _ ) =
                            Main.update Main.CancelTask loadedA

                        ( secondPending, _ ) =
                            Main.update Main.ConfirmCancel secondConfirming

                        ( afterOld, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) secondPending

                        ( afterNew, _ ) =
                            Main.update (Main.GotCancel 4 "task-example" (Ok cancelAcknowledgement)) afterOld
                    in
                    Expect.all
                        [ \_ -> Expect.equal Main.CancelPending afterOld.cancelStatus
                        , \_ -> Expect.equal (Main.CancelRequested) afterNew.cancelStatus
                        ]
                        ()
            , test "keeps a cancelled detail and row when a pre-cancel list response arrives" <|
                \_ ->
                    let
                        selected =
                            { sampleSummary | taskId = "task-example", state = "running" }

                        unselected =
                            modelWith runningDetail

                        base =
                            { unselected | sessions = [ selected ] }

                        ( listRefreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        ( confirming, _ ) =
                            Main.update Main.CancelTask listRefreshing

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel confirming

                        ( acknowledged, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) pending

                        stalePage =
                            samplePage [ selected ] Nothing

                        ( afterStale, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok stalePage)) acknowledged

                        ( afterRefreshError, _ ) =
                            Main.update (Main.GotRefresh 2 "task-example" (Err Api.BackendUnavailable)) afterStale
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "cancelling" ] (List.map .state afterStale.sessions)
                        , \_ -> Expect.equal [ "cancelling" ] (List.map .state afterRefreshError.sessions)
                        , \_ ->
                            case afterRefreshError.status of
                                Main.Loaded detail ->
                                    Expect.equal "cancelling" detail.session.state

                                _ ->
                                    Expect.fail "the detail changed after the refresh error"
                        ]
                        ()
            , test "keeps a newer A refresh pending after A to B to A" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( firstRefresh, _ ) =
                            Main.update Main.RefreshSession base

                        ( switchedB, _ ) =
                            Main.update (Main.SelectSession "task-b") firstRefresh

                        ( switchedA, _ ) =
                            Main.update (Main.SelectSession "task-example") switchedB

                        loadedA =
                            { switchedA | status = Main.Loaded runningDetail }

                        ( secondRefresh, _ ) =
                            Main.update Main.RefreshSession loadedA

                        ( afterOld, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok sampleDetail)) secondRefresh

                        ( afterNew, _ ) =
                            Main.update (Main.GotRefresh 4 "task-example" (Ok sampleDetail)) afterOld
                    in
                    Expect.all
                        [ \_ -> Expect.equal secondRefresh afterOld
                        , \_ -> Expect.equal True afterOld.refreshing
                        , \_ ->
                            case afterNew.status of
                                Main.Loaded detail ->
                                    Expect.equal "succeeded" detail.session.state

                                _ ->
                                    Expect.fail "the newer refresh was not accepted"
                        , \_ -> Expect.equal False afterNew.refreshing
                        ]
                        ()
            , test "an in-flight detail refresh cannot restore a cancelled state" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        ( confirming, _ ) =
                            Main.update Main.CancelTask base

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession confirming

                        ( pending, _ ) =
                            Main.update Main.ConfirmCancel refreshing

                        ( acknowledged, _ ) =
                            Main.update (Main.GotCancel 1 "task-example" (Ok cancelAcknowledgement)) pending

                        ( afterStaleRefresh, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok runningDetail)) acknowledged
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Main.CancelRequested) afterStaleRefresh.cancelStatus
                        , \_ ->
                            case afterStaleRefresh.status of
                                Main.Loaded detail ->
                                    Expect.equal "cancelling" detail.session.state

                                _ ->
                                    Expect.fail "the stale refresh replaced the detail"
                        , \_ -> Query.fromHtml (Main.view afterStaleRefresh) |> Query.hasNot [ Selector.text "Cancel task" ]
                        ]
                        ()
            ]
        , describe "logs"
            [ test "keeps the completion scroll flag after an attempt change" <|
                \_ ->
                    let
                        completed =
                            { sampleDetail
                                | session = { sampleSession | state = "succeeded" }
                                , attempts = [ sampleAttempt "attempt-one", sampleAttempt "attempt-two" ]
                            }

                        base =
                            modelWith runningDetail

                        model =
                            { base | refreshRequest = 1 }

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok completed)) model
                    in
                    Expect.equal True refreshed.forceLogScroll
            , test "does not retry an expired log cursor during polling" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsFailed Api.LogCursorExpired
                                , logsAutoRemaining = 0
                                , logsRequest = 4
                                , logCursor = "1"
                            }

                        ( polled, _ ) =
                            Main.update Main.Poll model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 4 polled.logsRequest
                        , \_ -> Expect.equal (Main.LogsFailed Api.LogCursorExpired) polled.logsStatus
                        , \_ ->
                            Query.fromHtml (Main.view polled)
                                |> Query.has [ Selector.text "Reload conversation" ]
                        ]
                        ()
            , test "retries a transient log polling failure with the same cursor" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsFailed Api.BackendUnavailable
                                , logsAutoRemaining = 0
                                , logsRequest = 4
                                , logCursor = "7"
                            }

                        ( polled, _ ) =
                            Main.update Main.Poll model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 5 polled.logsRequest
                        , \_ -> Expect.equal (Main.LogsLoading True) polled.logsStatus
                        , \_ -> Expect.equal "7" polled.logCursor
                        ]
                        ()
            , test "loads and appends log pages" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( loading, _ ) =
                            Main.update Main.LoadLogs base

                        ( loaded, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "first" ] "1"))) loading

                        ( loadingMore, _ ) =
                            Main.update Main.LoadNewerLogs loaded

                        ( loadedMore, _ ) =
                            Main.update (Main.GotLogs 2 "task-example" True (Ok (sampleLogsPage [ sampleLog 2 "second" ] "2"))) loadingMore
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ 1, 2 ] (List.map .seq loadedMore.logs)
                        , \_ -> Expect.equal "2" loadedMore.logCursor
                        , \_ -> Expect.equal Main.LogsReady loadedMore.logsStatus
                        ]
                        ()
            , test "consumes the forced scroll flag after one nonempty log page" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logs = [ sampleLog 1 "first" ]
                                , logCursor = "1"
                                , logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsReady
                                , forceLogScroll = True
                            }

                        ( loaded, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" True (Ok (sampleLogsPage [ sampleLog 2 "second" ] "2"))) model
                    in
                    Expect.equal False loaded.forceLogScroll
            , describe "scroll follow decision"
                [ test "follows when the viewport was at the bottom before a tall page was appended" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 2400 }
                                , viewport = { x = 0, y = 1000, width = 800, height = 800 }
                                }
                        in
                        Expect.equal True (Main.nearBottomBefore 1800 info)
                , test "does not follow when the viewport was scrolled above the previous bottom" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 2400 }
                                , viewport = { x = 0, y = 100, width = 800, height = 800 }
                                }
                        in
                        Expect.equal False (Main.nearBottomBefore 1800 info)
                , test "follows an initially non-scrollable conversation that becomes scrollable" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 2400 }
                                , viewport = { x = 0, y = 0, width = 800, height = 800 }
                                }
                        in
                        Expect.equal True (Main.nearBottomBefore 0 info)
                , test "follows when the internal scroll container first overflows" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 2400 }
                                , viewport = { x = 0, y = 0, width = 800, height = 800 }
                                }
                        in
                        Expect.all
                            [ \_ -> Expect.equal True (Main.shouldFollowScroll Main.ScrollFollow (Just Main.WindowScroll) True Main.ElementScroll 1800 info)
                            , \_ -> Expect.equal False (Main.shouldFollowScroll Main.ScrollFollow (Just Main.ElementScroll) True Main.ElementScroll 1800 info)
                            ]
                            ()
                , test "preserves follow intent when switching scroll targets while scrolled up" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 2400 }
                                , viewport = { x = 0, y = 100, width = 800, height = 800 }
                                }
                        in
                        Expect.all
                            [ \_ -> Expect.equal False (Main.shouldFollowScroll Main.ScrollFollow (Just Main.WindowScroll) False Main.ElementScroll 1800 info)
                            , \_ -> Expect.equal False (Main.shouldFollowScroll Main.ScrollFollow (Just Main.ElementScroll) False Main.WindowScroll 1800 info)
                            ]
                            ()
                , test "refreshes the baseline after collapsing tool output while following" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 1600 }
                                , viewport = { x = 0, y = 900, width = 800, height = 700 }
                                }
                        in
                        Expect.equal True (Main.shouldFollowScroll Main.ScrollLayoutChange (Just Main.ElementScroll) True Main.ElementScroll 1800 info)
                , test "preserves the user's scroll position after collapsing tool output when scrolled up" <|
                    \_ ->
                        let
                            info =
                                { scene = { width = 800, height = 1600 }
                                , viewport = { x = 0, y = 100, width = 800, height = 700 }
                                }
                        in
                        Expect.equal False (Main.shouldFollowScroll Main.ScrollLayoutChange (Just Main.ElementScroll) True Main.ElementScroll 1800 info)
                ]
            , test "continues auto-loading logs after recording the conversation scroll height" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsLoading False
                                , logsAutoRemaining = 1
                                , logCursor = ""
                            }

                        ( loaded, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "first" ] "1"))) model

                        ( scrolled, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = loaded.conversationScrollRequest
                                    , taskId = Just "task-example"
                                    , continueLogs = True
                                    }
                                    (Ok { target = Main.ElementScroll, sceneHeight = 640, following = True })
                                )
                                loaded
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 loaded.logsAutoRemaining
                        , \_ -> Expect.equal 640 scrolled.conversationSceneHeight
                        , \_ -> Expect.equal (Just Main.ElementScroll) scrolled.conversationScrollTarget
                        , \_ -> Expect.equal True scrolled.conversationFollowing
                        , \_ -> Expect.equal 0 scrolled.logsAutoRemaining
                        , \_ -> Expect.equal 2 scrolled.logsRequest
                        , \_ -> Expect.equal (Main.LogsLoading True) scrolled.logsStatus
                        ]
                        ()
            , test "stops auto-loading on an empty page" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsLoading False
                                , logsAutoRemaining = 1
                            }

                        ( emptyPage, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [] "0"))) model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 0 emptyPage.logsAutoRemaining
                        , \_ -> Expect.equal 0 emptyPage.conversationScrollRequest
                        ]
                        ()
            , test "stops auto-loading when the log cursor does not advance" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsLoading False
                                , logsAutoRemaining = 1
                                , logCursor = "1"
                            }

                        ( loaded, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "first" ] "1"))) model

                        ( scrolled, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = loaded.conversationScrollRequest
                                    , taskId = Just "task-example"
                                    , continueLogs = False
                                    }
                                    (Ok { target = Main.ElementScroll, sceneHeight = 640, following = True })
                                )
                                loaded
                    in
                    Expect.all
                        [ \_ -> Expect.equal 0 loaded.logsAutoRemaining
                        , \_ -> Expect.equal 1 scrolled.logsRequest
                        ]
                        ()
            , test "ignores a stale scroll result from the same task" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 5
                                , logsStatus = Main.LogsReady
                                , logsAutoRemaining = 1
                                , logCursor = "1"
                                , conversationSceneHeight = 100
                                , conversationScrollTarget = Just Main.ElementScroll
                                , conversationScrollRequest = 2
                            }

                        ( stale, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = 1
                                    , taskId = Just "task-example"
                                    , continueLogs = True
                                    }
                                    (Ok { target = Main.WindowScroll, sceneHeight = 999, following = False })
                                )
                                model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 100 stale.conversationSceneHeight
                        , \_ -> Expect.equal (Just Main.ElementScroll) stale.conversationScrollTarget
                        , \_ -> Expect.equal 1 stale.logsAutoRemaining
                        , \_ -> Expect.equal (Main.LogsReady) stale.logsStatus
                        , \_ -> Expect.equal 5 stale.logsRequest
                        ]
                        ()
            , test "updates follow intent from observed conversation scroll measurements" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , conversationFollowing = True
                                , conversationScrollObservation = 1
                                , conversationScrollTarget = Just Main.WindowScroll
                                , conversationSceneHeight = 1800
                            }

                        ( observed, _ ) =
                            Main.update
                                (Main.GotConversationScrollObserved 1
                                    (Ok { target = Main.ElementScroll, sceneHeight = 1600, following = False })
                                )
                                model
                    in
                    Expect.all
                        [ \_ -> Expect.equal False observed.conversationFollowing
                        , \_ -> Expect.equal (Just Main.ElementScroll) observed.conversationScrollTarget
                        , \_ -> Expect.equal 1600 observed.conversationSceneHeight
                        ]
                        ()
            , test "ignores stale observed conversation scroll measurements" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , conversationFollowing = False
                                , conversationScrollObservation = 2
                                , conversationScrollTarget = Just Main.ElementScroll
                                , conversationSceneHeight = 1600
                            }

                        ( stale, _ ) =
                            Main.update
                                (Main.GotConversationScrollObserved 1
                                    (Ok { target = Main.WindowScroll, sceneHeight = 999, following = True })
                                )
                                model
                    in
                    Expect.all
                        [ \_ -> Expect.equal False stale.conversationFollowing
                        , \_ -> Expect.equal (Just Main.ElementScroll) stale.conversationScrollTarget
                        , \_ -> Expect.equal 1600 stale.conversationSceneHeight
                        ]
                        ()
            , test "refreshes the scroll baseline on conversation layout changes without starting log loading" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsReady
                                , logsAutoRemaining = 1
                                , logCursor = "1"
                                , conversationSceneHeight = 1800
                                , conversationScrollTarget = Just Main.ElementScroll
                                , conversationScrollRequest = 2
                            }

                        ( changed, _ ) =
                            Main.update Main.ConversationLayoutChanged model
                    in
                    Expect.all
                        [ \_ -> Expect.equal 3 changed.conversationScrollRequest
                        , \_ -> Expect.equal 1 changed.logsAutoRemaining
                        , \_ -> Expect.equal 1 changed.logsRequest
                        , \_ -> Expect.equal (Main.LogsReady) changed.logsStatus
                        , \_ -> Expect.equal False changed.conversationScrollContinueLogs
                        ]
                        ()
            , test "carries pending auto-loading across an interleaved forced scroll" <|
                \_ ->
                    let
                        base =
                            modelWith runningDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsLoading False
                                , logsAutoRemaining = 1
                                , logCursor = ""
                                , refreshRequest = 1
                            }

                        ( loaded, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "first" ] "1"))) model

                        ( terminal, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok completedRunningAttempt)) loaded

                        ( staleA, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = loaded.conversationScrollRequest
                                    , taskId = Just "task-example"
                                    , continueLogs = True
                                    }
                                    (Ok { target = Main.ElementScroll, sceneHeight = 500, following = True })
                                )
                                terminal

                        ( latestB, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = terminal.conversationScrollRequest
                                    , taskId = Just "task-example"
                                    , continueLogs = terminal.conversationScrollContinueLogs
                                    }
                                    (Ok { target = Main.ElementScroll, sceneHeight = 900, following = True })
                                )
                                staleA
                    in
                    Expect.all
                        [ \_ -> Expect.equal 2 terminal.conversationScrollRequest
                        , \_ -> Expect.equal True terminal.conversationScrollContinueLogs
                        , \_ -> Expect.equal 1 staleA.logsAutoRemaining
                        , \_ -> Expect.equal 1 staleA.logsRequest
                        , \_ -> Expect.equal 0 latestB.logsAutoRemaining
                        , \_ -> Expect.equal 2 latestB.logsRequest
                        , \_ -> Expect.equal (Main.LogsLoading True) latestB.logsStatus
                        , \_ -> Expect.equal False latestB.conversationScrollContinueLogs
                        ]
                        ()
            , test "invalidates old scroll requests when the same task is reselected" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base
                                | logsTaskId = Just "task-example"
                                , logsRequest = 1
                                , logsStatus = Main.LogsReady
                                , logsAutoRemaining = 1
                                , logCursor = "1"
                                , conversationSceneHeight = 100
                                , conversationScrollTarget = Just Main.ElementScroll
                                , conversationScrollRequest = 1
                                , conversationScrollContinueLogs = True
                            }

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") model

                        ( reselected, _ ) =
                            Main.update (Main.SelectSession "task-example") switched

                        ( stale, _ ) =
                            Main.update
                                (Main.GotConversationScroll
                                    { requestId = 1
                                    , taskId = Just "task-example"
                                    , continueLogs = True
                                    }
                                    (Ok { target = Main.WindowScroll, sceneHeight = 999, following = False })
                                )
                                reselected
                    in
                    Expect.all
                        [ \_ -> Expect.equal 3 reselected.conversationScrollRequest
                        , \_ -> Expect.equal reselected.conversationSceneHeight stale.conversationSceneHeight
                        , \_ -> Expect.equal Nothing stale.conversationScrollTarget
                        , \_ -> Expect.equal False stale.conversationScrollContinueLogs
                        , \_ -> Expect.equal reselected.logsAutoRemaining stale.logsAutoRemaining
                        , \_ -> Expect.equal reselected.logsRequest stale.logsRequest
                        ]
                        ()
            , test "keeps newer-log loading available after an empty page" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( loading, _ ) =
                            Main.update Main.LoadLogs base

                        ( emptyPage, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [] "0"))) loading

                        ( loadingMore, _ ) =
                            Main.update Main.LoadNewerLogs emptyPage
                    in
                    Expect.all
                        [ \_ -> Expect.equal "0" emptyPage.logCursor
                        , \_ -> Query.fromHtml (Main.view emptyPage) |> Query.has [ Selector.text "Load newer logs" ]
                        , \_ -> Expect.equal (Just ( "task-example", Just "0" )) (Main.nextLogsRequest emptyPage)
                        , \_ -> Expect.equal (Main.LogsLoading True) loadingMore.logsStatus
                        ]
                        ()
            , test "uses the log page cursor instead of the detail cursor" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | logCursor = "213" }

                        base =
                            modelWith detail

                        model =
                            { base
                                | logCursor = "1"
                                , logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsReady
                            }
                    in
                    Expect.equal (Just ( "task-example", Just "1" )) (Main.nextLogsRequest model)
            , test "replaces logs when the cursor expiration requires a reload" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( loading, _ ) =
                            Main.update Main.LoadLogs base

                        ( firstPage, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "old" ] "1"))) loading

                        ( loadingMore, _ ) =
                            Main.update Main.LoadNewerLogs firstPage

                        ( expired, _ ) =
                            Main.update (Main.GotLogs 2 "task-example" True (Err Api.LogCursorExpired)) loadingMore

                        ( reloading, _ ) =
                            Main.update Main.LoadLogs expired

                        ( reloaded, _ ) =
                            Main.update (Main.GotLogs 3 "task-example" False (Ok (sampleLogsPage [ sampleLog 5 "new" ] "5"))) reloading
                    in
                    Expect.all
                        [ \_ -> Expect.equal "1" firstPage.logCursor
                        , \_ -> Expect.equal (Main.LogsFailed Api.LogCursorExpired) expired.logsStatus
                        , \_ -> Query.fromHtml (Main.view expired) |> Query.has [ Selector.text "Reload logs" ]
                        , \_ -> Expect.equal [ 5 ] (List.map .seq reloaded.logs)
                        , \_ -> Expect.equal "5" reloaded.logCursor
                        ]
                        ()
            , test "does not let an old A response overwrite a new A load" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( firstLoad, _ ) =
                            Main.update Main.LoadLogs base

                        ( switchedB, _ ) =
                            Main.update (Main.SelectSession "task-b") firstLoad

                        ( switchedA, _ ) =
                            Main.update (Main.SelectSession "task-example") switchedB

                        loadedA =
                            { switchedA | status = Main.Loaded sampleDetail }

                        ( secondLoad, _ ) =
                            Main.update Main.LoadLogs loadedA

                        ( secondPage, _ ) =
                            Main.update (Main.GotLogs 4 "task-example" False (Ok (sampleLogsPage [ sampleLog 2 "second A" ] "2"))) secondLoad

                        ( afterOldA, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "old A" ] "1"))) secondPage
                    in
                    Expect.equal [ 2 ] (List.map .seq afterOldA.logs)
            , test "ignores logs for a task after switching selection" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        ( loadingA, _ ) =
                            Main.update Main.LoadLogs base

                        ( switched, _ ) =
                            Main.update (Main.SelectSession "task-other") loadingA

                        ( afterOld, _ ) =
                            Main.update (Main.GotLogs 1 "task-example" False (Ok (sampleLogsPage [ sampleLog 1 "stale" ] "1"))) switched
                    in
                    Expect.all
                        [ \_ -> Expect.equal [] afterOld.logs
                        , \_ -> Expect.equal (Just "task-other") afterOld.logsTaskId
                        , \_ -> Expect.equal (Main.LogsLoading False) afterOld.logsStatus
                        ]
                        ()
            ]
        , describe "task URL routing"
            [ test "loads a task from /tasks/<task-id>" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        url =
                            Url.fromString "http://localhost/tasks/task-request"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) start)) url
                    in
                    case routed of
                        Just model ->
                            case model.status of
                                Main.Loading taskId _ ->
                                    Expect.equal "task-request" taskId

                                _ ->
                                    Expect.fail "the task URL did not start loading the task"

                        Nothing ->
                            Expect.fail "could not build the task URL"
            , test "shows an error for an invalid task URL" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        url =
                            Url.fromString "http://localhost/tasks/bad%21id"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) start)) url
                    in
                    case routed of
                        Just model ->
                            Expect.equal (Main.Failed Api.InvalidTaskId) model.status

                        Nothing ->
                            Expect.fail "could not build the invalid task URL"
            , test "clears the previous task state on an invalid task URL" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        loaded =
                            { start
                                | status = Main.Loaded sampleDetail
                                , currentPath = "/tasks/task-example"
                                , logs = [ sampleLog 1 "old" ]
                                , logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsReady
                                , workspaceStatus = Main.WorkspaceReady
                                , workspaceTaskId = Just "task-example"
                                , selectedFilePath = Just "README.md"
                                , fileContent = "saved"
                                , fileBaseline = "saved"
                                , instructionDraft = "next"
                            }

                        url =
                            Url.fromString "http://localhost/tasks/bad%21id"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) loaded)) url
                    in
                    case routed of
                        Just model ->
                            Expect.all
                                [ \_ -> Expect.equal (Main.Failed Api.InvalidTaskId) model.status
                                , \_ -> Expect.equal [] model.logs
                                , \_ -> Expect.equal Nothing model.selectedFilePath
                                , \_ -> Expect.equal "" model.fileContent
                                , \_ -> Expect.equal "" model.instructionDraft
                                , \_ -> Expect.equal Main.WorkspaceIdle model.workspaceStatus
                                ]
                                ()

                        Nothing ->
                            Expect.fail "could not build the invalid task URL"
            , test "protects a dirty file from browser navigation" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        loaded =
                            { start
                                | status = Main.Loaded sampleDetail
                                , currentPath = "/tasks/task-example"
                                , selectedFilePath = Just "README.md"
                                , fileContent = "new"
                                , fileBaseline = "old"
                            }

                        url =
                            Url.fromString "http://localhost/"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) loaded)) url
                    in
                    case routed of
                        Just model ->
                            case model.status of
                                Main.Loaded detail ->
                                    Expect.equal "task-example" detail.session.taskId

                                _ ->
                                    Expect.fail "the dirty task was replaced"

                        Nothing ->
                            Expect.fail "could not build the root URL"
            , test "protects a pending creation from an invalid task URL" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        pending =
                            { start | createStatus = Main.CreatePending, createOpen = True }

                        url =
                            Url.fromString "http://localhost/tasks/bad%21id"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) pending)) url
                    in
                    case routed of
                        Just model ->
                            Expect.all
                                [ \_ -> Expect.equal Main.CreatePending model.createStatus
                                , \_ -> Expect.equal True model.createOpen
                                , \_ -> Expect.equal Main.Idle model.status
                                ]
                                ()

                        Nothing ->
                            Expect.fail "could not build the invalid task URL"
            , test "protects a pending creation from browser navigation" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        pending =
                            { start | createStatus = Main.CreatePending, createOpen = True }

                        url =
                            Url.fromString "http://localhost/tasks/task-other"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) pending)) url
                    in
                    case routed of
                        Just model ->
                            Expect.all
                                [ \_ -> Expect.equal Main.CreatePending model.createStatus
                                , \_ -> Expect.equal True model.createOpen
                                ]
                                ()

                        Nothing ->
                            Expect.fail "could not build the task URL"

            , test "returns to the task list at /" <|
                \_ ->
                    let
                        start =
                            Tuple.first (Main.init ())

                        loaded =
                            { start | status = Main.Loaded sampleDetail, recentOpen = False }

                        url =
                            Url.fromString "http://localhost/"

                        routed =
                            Maybe.map (\value -> Tuple.first (Main.update (Main.UrlChanged value) loaded)) url
                    in
                    case routed of
                        Just model ->
                            Expect.all
                                [ \_ -> Expect.equal Main.Idle model.status
                                , \_ -> Expect.equal True model.recentOpen
                                ]
                                ()

                        Nothing ->
                            Expect.fail "could not build the root URL"
            ]

        , describe "session list"
            [ test "orders unfinished tasks first, then most recently updated" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        activeNewer =
                            pollSummary "task-active-newer" "2026-01-01T00:04:00Z" "queued"

                        activeOlder =
                            pollSummary "task-active-older" "2026-01-01T00:03:00Z" "running"

                        finishedNewer =
                            pollSummary "task-finished-newer" "2026-01-01T00:05:00Z" "succeeded"

                        finishedOlder =
                            pollSummary "task-finished-older" "2026-01-01T00:01:00Z" "failed"

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | sessions = [ finishedOlder, activeOlder, finishedNewer, activeNewer ]
                                        , recentOpen = True
                                    }
                                )

                        rows =
                            page
                                |> Query.find [ Selector.class "session-list" ]
                                |> Query.findAll [ Selector.class "session-prompt" ]
                    in
                    Expect.all
                        [ \_ -> Query.index 0 rows |> Query.has [ Selector.text "task-active-newer" ]
                        , \_ -> Query.index 1 rows |> Query.has [ Selector.text "task-active-older" ]
                        , \_ -> Query.index 2 rows |> Query.has [ Selector.text "task-finished-newer" ]
                        , \_ -> Query.index 3 rows |> Query.has [ Selector.text "task-finished-older" ]
                        ]
                        ()
            , test "breaks updated-time ties by task ID descending like the API" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        lower =
                            pollSummary "task-1" "2026-01-01T00:04:00Z" "running"

                        higher =
                            pollSummary "task-2" "2026-01-01T00:04:00Z" "running"

                        rows =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | sessions = [ lower, higher ]
                                        , recentOpen = True
                                    }
                                )
                                |> Query.find [ Selector.class "session-list" ]
                                |> Query.findAll [ Selector.class "session-prompt" ]
                    in
                    Expect.all
                        [ \_ -> Query.index 0 rows |> Query.has [ Selector.text "task-2" ]
                        , \_ -> Query.index 1 rows |> Query.has [ Selector.text "task-1" ]
                        ]
                        ()
            , test "sidebar preview uses the same unfinished-first ordering" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        finished =
                            pollSummary "task-finished" "2026-01-01T00:09:00Z" "succeeded"

                        active =
                            pollSummary "task-active" "2026-01-01T00:01:00Z" "running"

                        page =
                            Query.fromHtml
                                (Main.view
                                    { base
                                        | sessions = [ finished, active ]
                                    }
                                )
                    in
                    page
                        |> Query.find [ Selector.class "sidebar-preview" ]
                        |> Query.findAll [ Selector.class "preview-title" ]
                        |> Query.index 0
                        |> Query.has [ Selector.text "task-active" ]
            , test "deduplicates a task returned again after a cursor task moves" <|
                \_ ->
                    let
                        model =
                            modelWith sampleDetail

                        base =
                            { model
                                | sessions = [ sampleSummary ]
                                , nextCursor = Just "task-next"
                                , sessionsStatus = Main.SessionsReady
                                , sessionsRequest = 1
                            }

                        ( loadingMore, _ ) =
                            Main.update Main.LoadMoreSessions base

                        movedSummary =
                            { sampleSummary | state = "succeeded", updatedAt = "2026-01-01T00:05:00Z" }

                        ( loaded, _ ) =
                            Main.update (Main.GotSessions 2 True (Ok (samplePage [ sampleSummary, movedSummary ] Nothing))) loadingMore
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "task-summary" ] (List.map .taskId loaded.sessions)
                        , \_ -> Expect.equal [ "succeeded" ] (List.map .state loaded.sessions)
                        ]
                        ()
            , test "renders merged sessions in unfinished-first order after a cursor task moves" <|
                \_ ->
                    let
                        model =
                            modelWith sampleDetail

                        activeA =
                            pollSummary "task-active-a" "2026-01-01T00:05:00Z" "running"

                        activeB =
                            pollSummary "task-active-b" "2026-01-01T00:04:00Z" "running"

                        activeC =
                            pollSummary "task-active-c" "2026-01-01T00:06:00Z" "running"

                        completedA =
                            { activeA | state = "succeeded", updatedAt = "2026-01-01T00:07:00Z" }

                        base =
                            { model
                                | sessions = [ activeA, activeB ]
                                , nextCursor = Just "task-next"
                                , sessionsStatus = Main.SessionsReady
                                , sessionsRequest = 1
                            }

                        ( loadingMore, _ ) =
                            Main.update Main.LoadMoreSessions base

                        ( loaded, _ ) =
                            Main.update (Main.GotSessions 2 True (Ok (samplePage [ activeC, completedA ] Nothing))) loadingMore

                        rows =
                            Query.fromHtml (Main.view { loaded | recentOpen = True })
                                |> Query.find [ Selector.class "session-list" ]
                                |> Query.findAll [ Selector.class "session-prompt" ]
                    in
                    Expect.all
                        [ \_ -> Query.index 0 rows |> Query.has [ Selector.text "task-active-c" ]
                        , \_ -> Query.index 1 rows |> Query.has [ Selector.text "task-active-b" ]
                        , \_ -> Query.index 2 rows |> Query.has [ Selector.text "task-active-a" ]
                        ]
                        ()
            , test "appends the next page and updates the cursor" <|
                \_ ->
                    let
                        model =
                            modelWith sampleDetail

                        base =
                            { model
                                | sessions = [ sampleSummary ]
                                , nextCursor = Just "task-next"
                                , sessionsStatus = Main.SessionsReady
                                , sessionsRequest = 1
                            }

                        ( loadingMore, _ ) =
                            Main.update Main.LoadMoreSessions base

                        secondSummary =
                            { sampleSummary | taskId = "task-second" }

                        ( loaded, _ ) =
                            Main.update (Main.GotSessions 2 True (Ok (samplePage [ secondSummary ] Nothing))) loadingMore
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ sampleSummary, secondSummary ] loaded.sessions
                        , \_ -> Expect.equal Nothing loaded.nextCursor
                        , \_ -> Expect.equal Main.SessionsReady loaded.sessionsStatus
                        ]
                        ()
            , test "ignores a stale next-page response after refresh" <|
                \_ ->
                    let
                        model =
                            modelWith sampleDetail

                        base =
                            { model
                                | sessions = [ sampleSummary ]
                                , nextCursor = Just "task-next"
                                , sessionsStatus = Main.SessionsReady
                                , sessionsRequest = 1
                            }

                        ( loadingMore, _ ) =
                            Main.update Main.LoadMoreSessions base

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSessions loadingMore

                        stalePage =
                            samplePage [ sampleSummary ] (Just "stale-cursor")

                        ( afterStale, _ ) =
                            Main.update (Main.GotSessions 2 True (Ok stalePage)) refreshing

                        freshSummary =
                            { sampleSummary | taskId = "task-fresh" }

                        freshPage =
                            samplePage [ freshSummary ] Nothing

                        ( afterFresh, _ ) =
                            Main.update (Main.GotSessions 3 False (Ok freshPage)) afterStale
                    in
                    Expect.all
                        [ \_ ->
                            case afterStale.sessionsStatus of
                                Main.SessionsLoading False ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "a stale page changed the refresh state"
                        , \_ -> Expect.equal [ sampleSummary ] afterStale.sessions
                        , \_ -> Expect.equal refreshing.nextCursor afterStale.nextCursor
                        , \_ -> Expect.equal [ freshSummary ] afterFresh.sessions
                        , \_ -> Expect.equal Nothing afterFresh.nextCursor
                        , \_ -> Expect.equal Main.SessionsReady afterFresh.sessionsStatus
                        ]
                        ()
            , test "keeps the selected summary in sync after a detail refresh" <|
                \_ ->
                    let
                        selected =
                            { sampleSummary | taskId = "task-example", state = "running" }

                        unselected =
                            modelWith runningDetail

                        base =
                            { unselected | sessions = [ selected ] }

                        refreshedDetail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | state = "succeeded"
                                        , updatedAt = "2026-01-01T00:05:00Z"
                                    }
                            }

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSession base

                        ( refreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok refreshedDetail)) refreshing

                        listRow =
                            Query.fromHtml (Main.view { refreshed | recentOpen = True })
                                |> Query.find [ Selector.class "session-list" ]
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "succeeded" ] (List.map .state refreshed.sessions)
                        , \_ -> listRow |> Query.has [ Selector.text "Succeeded" ]
                        , \_ -> listRow |> Query.has [ Selector.text "2026-01-01 00:05" ]
                        ]
                        ()
            , test "orders fractional list timestamps against detail timestamps" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | state = "succeeded"
                                        , updatedAt = "2026-01-01T00:01:00Z"
                                    }
                            }

                        selected =
                            { sampleSummary
                                | taskId = "task-example"
                                , state = "running"
                                , updatedAt = "2026-01-01T00:01:00Z"
                            }

                        unselected =
                            modelWith detail

                        base =
                            { unselected | sessions = [ selected ] }

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        page =
                            samplePage [ { selected | state = "failed", updatedAt = "2026-01-01T00:01:00.1Z" } ] Nothing

                        ( after, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok page)) refreshing
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "failed" ] (List.map .state after.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:01:00.1Z" ] (List.map .updatedAt after.sessions)
                        ]
                        ()
            , test "treats equal fractional instants as a tie in favor of detail" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | state = "succeeded"
                                        , updatedAt = "2026-01-01T00:01:00.100Z"
                                    }
                            }

                        selected =
                            { sampleSummary
                                | taskId = "task-example"
                                , state = "running"
                                , updatedAt = "2026-01-01T00:01:00.1Z"
                            }

                        unselected =
                            modelWith detail

                        base =
                            { unselected | sessions = [ selected ] }

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        page =
                            samplePage [ { selected | state = "failed", updatedAt = "2026-01-01T00:01:00.1Z" } ] Nothing

                        ( after, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok page)) refreshing
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "succeeded" ] (List.map .state after.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:01:00.100Z" ] (List.map .updatedAt after.sessions)
                        ]
                        ()
            , test "does not let a later list response roll back a newer row snapshot" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | state = "succeeded"
                                        , updatedAt = "2026-01-01T00:01:00Z"
                                    }
                            }

                        current =
                            { sampleSummary
                                | taskId = "task-example"
                                , state = "failed"
                                , updatedAt = "2026-01-01T00:06:00Z"
                            }

                        unselected =
                            modelWith detail

                        base =
                            { unselected | sessions = [ current ] }

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        page =
                            samplePage [ { current | state = "running", updatedAt = "2026-01-01T00:04:00Z" } ] Nothing

                        ( after, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok page)) refreshing
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "failed" ] (List.map .state after.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:06:00Z" ] (List.map .updatedAt after.sessions)
                        ]
                        ()
            , test "indexes duplicate current rows by their newest snapshot" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail
                                | session =
                                    { sampleSession
                                        | state = "succeeded"
                                        , updatedAt = "2026-01-01T00:01:00Z"
                                    }
                            }

                        newest =
                            { sampleSummary
                                | taskId = "task-example"
                                , state = "failed"
                                , updatedAt = "2026-01-01T00:06:00Z"
                            }

                        olderDuplicate =
                            { newest | state = "running", updatedAt = "2026-01-01T00:04:00Z" }

                        unselected =
                            modelWith detail

                        base =
                            { unselected | sessions = [ newest, olderDuplicate ] }

                        ( refreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        page =
                            samplePage [ { newest | state = "running", updatedAt = "2026-01-01T00:05:00Z" } ] Nothing

                        ( after, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok page)) refreshing
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "failed" ] (List.map .state after.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:06:00Z" ] (List.map .updatedAt after.sessions)
                        ]
                        ()
            , test "does not let a stale list response restore an older selected state" <|
                \_ ->
                    let
                        selected =
                            { sampleSummary | taskId = "task-example", state = "running" }

                        unselected =
                            modelWith runningDetail

                        base =
                            { unselected | sessions = [ selected ] }

                        ( listRefreshing, _ ) =
                            Main.update Main.RefreshSessions base

                        ( detailRefreshing, _ ) =
                            Main.update Main.RefreshSession listRefreshing

                        refreshedDetail =
                            { sampleDetail | session = { sampleSession | state = "succeeded" } }

                        ( detailRefreshed, _ ) =
                            Main.update (Main.GotRefresh 1 "task-example" (Ok refreshedDetail)) detailRefreshing

                        stalePage =
                            samplePage [ { selected | state = "running" } ] Nothing

                        ( afterStale, _ ) =
                            Main.update (Main.GotSessions 1 False (Ok stalePage)) detailRefreshed

                        ( listRefreshingAgain, _ ) =
                            Main.update Main.RefreshSessions afterStale

                        freshPage =
                            samplePage [ { selected | state = "failed", updatedAt = "2026-01-01T00:06:00Z" } ] Nothing

                        ( afterFresh, _ ) =
                            Main.update (Main.GotSessions 2 False (Ok freshPage)) listRefreshingAgain
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ "succeeded" ] (List.map .state afterStale.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:01:00Z" ] (List.map .updatedAt afterStale.sessions)
                        , \_ -> Expect.equal [ "failed" ] (List.map .state afterFresh.sessions)
                        , \_ -> Expect.equal [ "2026-01-01T00:06:00Z" ] (List.map .updatedAt afterFresh.sessions)
                        ]
                        ()
            , test "renders a session summary and links it to the inspector" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base | sessions = [ sampleSummary ], recentOpen = True }

                        list =
                            Query.fromHtml (Main.view model)
                                |> Query.find [ Selector.class "session-list" ]
                    in
                    Expect.all
                        [ \_ -> list |> Query.has [ Selector.text "task-summary" ]
                        , \_ -> list |> Query.has [ Selector.text "summary prompt" ]
                        , \_ -> list |> Query.has [ Selector.text "Succeeded" ]
                        ]
                        ()
            , test "selecting a summary starts loading that task" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        model =
                            { base | sessions = [ sampleSummary ] }

                        ( updated, _ ) =
                            Main.update (Main.SelectSession "task-summary") model
                    in
                    case updated.status of
                        Main.Loading taskId _ ->
                            Expect.equal "task-summary" taskId

                        _ ->
                            Expect.fail "selecting a summary did not start a load"
            ]
        , describe "timestamp formatting"
            [ test "formats explicit timezones with date rollover" <|
                \_ ->
                    let
                        jst =
                            Time.customZone 540 []

                        est =
                            Time.customZone -300 []
                    in
                    Expect.all
                        [ \_ -> Expect.equal "2026-01-01 20:30:45" (Main.formatTimestamp Time.utc "2026-01-01T20:30:45Z")
                        , \_ -> Expect.equal "2026-01-02 05:30:45" (Main.formatTimestamp jst "2026-01-01T20:30:45Z")
                        , \_ -> Expect.equal "2025-12-31 21:30:45" (Main.formatTimestamp est "2026-01-01T02:30:45Z")
                        , \_ -> Expect.equal "2026-01-02 05:30" (Main.formatCompactTimestamp jst "2026-01-01T20:30:45Z")
                        ]
                        ()
            , test "accepts fractional seconds and valid leap days" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            Expect.equal "2026-01-02 05:30:45"
                                (Main.formatTimestamp (Time.customZone 540 []) "2026-01-01T20:30:45.123456789Z")
                        , \_ ->
                            Expect.equal "2024-02-29 00:00:00"
                                (Main.formatTimestamp Time.utc "2024-02-29T00:00:00Z")
                        ]
                        ()
            , test "falls back to the raw value for invalid timestamps" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "not-a-timestamp" (Main.formatTimestamp Time.utc "not-a-timestamp")
                        , \_ -> Expect.equal "2026-01-01T20:30:45" (Main.formatTimestamp Time.utc "2026-01-01T20:30:45")
                        , \_ -> Expect.equal "2026-13-01T00:00:00Z" (Main.formatTimestamp Time.utc "2026-13-01T00:00:00Z")
                        , \_ -> Expect.equal "2026-02-30T00:00:00Z" (Main.formatTimestamp Time.utc "2026-02-30T00:00:00Z")
                        , \_ -> Expect.equal "2026-01-01T20:30:45.Z" (Main.formatTimestamp Time.utc "2026-01-01T20:30:45.Z")
                        , \_ -> Expect.equal "2026-01-01-extraT20:30:45Z" (Main.formatTimestamp Time.utc "2026-01-01-extraT20:30:45Z")
                        ]
                        ()
            , test "falls back before the local zone is loaded" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "2026-01-01T20:30:45Z" (Main.displayTimestamp Nothing "2026-01-01T20:30:45Z")
                        , \_ -> Expect.equal "2026-01-01 20:30" (Main.displayCompactTimestamp Nothing "2026-01-01T20:30:45Z")
                        ]
                        ()
            , test "renders detail, attempt, and list timestamps in the model timezone" <|
                \_ ->
                    let
                        base =
                            modelWith sampleDetail

                        listModel =
                            { base
                                | timeZone = Just (Time.customZone 540 [])
                                , sessions = [ sampleSummary ]
                                , recentOpen = True
                            }

                        detailModel =
                            { base
                                | timeZone = Just (Time.customZone 540 [])
                                , logs = [ sampleLog 1 "hello" ]
                                , logsTaskId = Just "task-example"
                                , logsStatus = Main.LogsReady
                            }

                        listPage =
                            Query.fromHtml (Main.view listModel)

                        detailPage =
                            Query.fromHtml (Main.view detailModel)
                    in
                    Expect.all
                        [ \_ ->
                            listPage
                                |> Query.find [ Selector.class "task-time" ]
                                |> Query.has [ Selector.text "2026-01-01 09:01" ]
                        , \_ ->
                            listPage
                                |> Query.find [ Selector.class "task-time" ]
                                |> Query.has [ Selector.attribute (Attributes.title "2026-01-01T00:01:00Z") ]
                        , \_ ->
                            detailPage
                                |> Query.findAll [ Selector.class "attempt-times" ]
                                |> Query.index 0
                                |> Query.has
                                    [ Selector.containing [ Selector.text "2026-01-01 09:00:00" ]
                                    , Selector.containing [ Selector.text "2026-01-01 09:00:30" ]
                                    ]
                        , \_ ->
                            detailPage
                                |> Query.find [ Selector.class "logs" ]
                                |> Query.has [ Selector.containing [ Selector.text "2026-01-01 09:00:00" ] ]
                        ]
                        ()
            ]
        , describe "text rendering"
            [ test "renders a markup-like prompt literally" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | prompt = "<b>literal</b>" } }
                    in
                    Query.fromHtml (Main.view (modelWith detail))
                        |> Query.has [ Selector.text "<b>literal</b>" ]
            , test "does not create an element from prompt markup" <|
                \_ ->
                    let
                        detail =
                            { sampleDetail | session = { sampleSession | prompt = "<b>literal</b>" } }
                    in
                    Query.fromHtml (Main.view (modelWith detail))
                        |> Query.hasNot [ Selector.tag "b" ]
            ]
        ]
