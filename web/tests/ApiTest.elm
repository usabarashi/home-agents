module ApiTest exposing (cancelSuite, createSuite, errorSuite, logsSuite, resumeSuite, sessionsSuite, suite, taskIdSuite, workspaceSuite)

import Api
import Dict
import Expect
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Test exposing (Test, describe, test)


fixture : String
fixture =
    """
    {
      "session": {
        "task_id": "task-example",
        "created_at": "2026-01-01T00:00:00Z",
        "updated_at": "2026-01-01T00:01:00Z",
        "state": "succeeded",
        "prompt": "<b>do not render as HTML</b>",
        "repository": null,
        "client": { "label": "test-client" }
      },
      "attempts": [
        {
          "attempt_id": "attempt-one",
          "state": "succeeded",
          "started_at": "2026-01-01T00:00:00Z",
          "finished_at": "2026-01-01T00:00:30Z"
        },
        {
          "attempt_id": "attempt-two",
          "state": "succeeded",
          "step": "checking files",
          "prompt": "continue with tests",
          "started_at": "2026-01-01T00:00:40Z",
          "finished_at": "2026-01-01T00:01:00Z"
        }
      ],
      "changed_files": [ "src/Main.elm" ],
      "log_cursor": "42"
    }
    """


suite : Test
suite =
    describe "session detail decoding"
        [ test "decodes the session and attempts" <|
            \_ ->
                Decode.decodeString Api.decodeSessionDetail fixture
                    |> Result.map
                        (\detail ->
                            { taskId = detail.session.taskId
                            , attempts = List.length detail.attempts
                            , changedFiles = detail.changedFiles
                            , logCursor = detail.logCursor
                            }
                        )
                    |> Expect.equal
                        (Ok
                            { taskId = "task-example"
                            , attempts = 2
                            , changedFiles = [ "src/Main.elm" ]
                            , logCursor = "42"
                            }
                        )
        , test "marks the last attempt as current" <|
            \_ ->
                Decode.decodeString Api.decodeSessionDetail fixture
                    |> Result.toMaybe
                    |> Maybe.andThen Api.currentAttempt
                    |> Maybe.map .attemptId
                    |> Expect.equal (Just "attempt-two")
        , test "decodes the current attempt step" <|
            \_ ->
                Decode.decodeString Api.decodeSessionDetail fixture
                    |> Result.toMaybe
                    |> Maybe.andThen Api.currentAttempt
                    |> Maybe.andThen .step
                    |> Expect.equal (Just "checking files")
        , test "decodes the current attempt prompt" <|
            \_ ->
                Decode.decodeString Api.decodeSessionDetail fixture
                    |> Result.toMaybe
                    |> Maybe.andThen Api.currentAttempt
                    |> Maybe.andThen .prompt
                    |> Expect.equal (Just "continue with tests")
        , test "decodes a missing step as Nothing" <|
            \_ ->
                case Decode.decodeString Api.decodeSessionDetail fixture of
                    Err error ->
                        Expect.fail (Decode.errorToString error)

                    Ok detail ->
                        case List.head detail.attempts of
                            Nothing ->
                                Expect.fail "the fixture attempt was not decoded"

                            Just attempt ->
                                Expect.equal Nothing attempt.step
        , test "decodes a null step as Nothing" <|
            \_ ->
                case Decode.decodeString Api.decodeSessionDetail (String.replace "\"checking files\"" "null" fixture) of
                    Err error ->
                        Expect.fail (Decode.errorToString error)

                    Ok detail ->
                        case Api.currentAttempt detail of
                            Nothing ->
                                Expect.fail "the current attempt was not decoded"

                            Just attempt ->
                                Expect.equal Nothing attempt.step
        , test "preserves prompt text" <|
            \_ ->
                Decode.decodeString Api.decodeSessionDetail fixture
                    |> Result.toMaybe
                    |> Maybe.map .session
                    |> Maybe.map .prompt
                    |> Expect.equal (Just "<b>do not render as HTML</b>")
        ]


sessionsFixture : String
sessionsFixture =
    """
    {
      "items": [
        {
          "task_id": "task-one",
          "created_at": "2026-01-01T00:00:00Z",
          "updated_at": "2026-01-01T00:01:00Z",
          "state": "succeeded",
          "prompt_excerpt": "first task",
          "repository": "demo",
          "client": { "label": "test-client" }
        },
        {
          "task_id": "task-two",
          "created_at": "2026-01-01T00:02:00Z",
          "updated_at": "2026-01-01T00:03:00Z",
          "state": "running",
          "prompt_excerpt": "second task",
          "repository": null,
          "client": { "label": "other-client" }
        }
      ],
      "next_cursor": "task-two",
      "unfinished_count": 1
    }
    """


sessionsSuite : Test
sessionsSuite =
    describe "session list decoding"
        [ test "builds the first-page URL without a cursor" <|
            \_ ->
                Expect.equal "/api/v1/sessions?limit=50" (Api.sessionsUrl Nothing)
        , test "percent-encodes a cursor" <|
            \_ ->
                Expect.equal "/api/v1/sessions?limit=50&cursor=task%2Fone" (Api.sessionsUrl (Just "task/one"))
        , test "decodes summaries and the cursor" <|
            \_ ->
                Decode.decodeString Api.decodeSessionsPage sessionsFixture
                    |> Result.map
                        (\page ->
                            { taskIds = List.map .taskId page.items
                            , states = List.map .state page.items
                            , repositories = List.map .repository page.items
                            , nextCursor = page.nextCursor
                            , unfinishedCount = page.unfinishedCount
                            }
                        )
                    |> Expect.equal
                        (Ok
                            { taskIds = [ "task-one", "task-two" ]
                            , states = [ "succeeded", "running" ]
                            , repositories = [ Just "demo", Nothing ]
                            , nextCursor = Just "task-two"
                            , unfinishedCount = 1
                            }
                        )
        ]


logsFixture : String
logsFixture =
    """
    {
      "entries": [
        {
          "seq": 7,
          "ts": "2026-01-01T00:00:07Z",
          "stream": "runner",
          "level": "info",
          "message": "log line"
        }
      ],
      "next_cursor": "7"
    }
    """


logsSuite : Test
logsSuite =
    describe "log page decoding"
        [ test "builds the first log URL" <|
            \_ ->
                Expect.equal "/api/v1/tasks/task-one/logs?limit=1000" (Api.logsUrl "task-one" Nothing)
        , test "encodes the since cursor" <|
            \_ ->
                Expect.equal "/api/v1/tasks/task-one/logs?limit=1000&since=7" (Api.logsUrl "task-one" (Just "7"))
        , test "decodes entries and the next cursor" <|
            \_ ->
                Decode.decodeString Api.decodeLogsPage logsFixture
                    |> Result.map
                        (\page ->
                            { entries = List.map (\entry -> ( entry.seq, entry.message )) page.entries
                            , nextCursor = page.nextCursor
                            }
                        )
                    |> Expect.equal
                        (Ok
                            { entries = [ ( 7, "log line" ) ]
                            , nextCursor = "7"
                            }
                        )
        , test "maps a 400 to an expired log cursor" <|
            \_ ->
                Api.handleLogsResponse (Http.BadStatus_ (metadata 400) "{}")
                    |> isLogCursorExpired
                    |> Expect.equal True
        ]


cancelFixture : String
cancelFixture =
    """
    {
      "task_id": "task-example",
      "attempt_id": "attempt-one",
      "state": "cancelling"
    }
    """


cancelSuite : Test
cancelSuite =
    describe "task cancellation"
        [ test "builds the cancel URL" <|
            \_ ->
                Expect.equal "/api/v1/tasks/task-one/cancel" (Api.cancelUrl "task-one")
        , test "decodes the cancellation acknowledgement" <|
            \_ ->
                Decode.decodeString Api.decodeCancelTask cancelFixture
                    |> Expect.equal
                        (Ok
                            { taskId = "task-example"
                            , attemptId = "attempt-one"
                            , state = "cancelling"
                            }
                        )
        , test "maps a 409 to a non-cancellable task" <|
            \_ ->
                Api.handleCancelResponse (Http.BadStatus_ (metadata 409) "{}")
                    |> isTaskNotCancellable
                    |> Expect.equal True
        ]


resumeFixture : String
resumeFixture =
    """
    {
      "task_id": "task-example",
      "attempt_id": "attempt-two",
      "state": "queued"
    }
    """


resumeSuite : Test
resumeSuite =
    describe "task resume"
        [ test "builds the resume URL" <|
            \_ ->
                Expect.equal "/api/v1/tasks/task-one/resume" (Api.resumeUrl "task-one")
        , test "builds the instruction URL" <|
            \_ ->
                Expect.equal "/api/v1/tasks/task-one/messages" (Api.instructionUrl "task-one")
        , test "decodes the resume acknowledgement" <|
            \_ ->
                Decode.decodeString Api.decodeResumeTask resumeFixture
                    |> Expect.equal
                        (Ok
                            { taskId = "task-example"
                            , attemptId = "attempt-two"
                            , state = "queued"
                            }
                        )
        , test "maps a 409 to a non-resumable task" <|
            \_ ->
                Api.handleResumeResponse (Http.BadStatus_ (metadata 409) "{}")
                    |> isTaskNotResumable
                    |> Expect.equal True
        , test "maps a 501 to an unavailable runner" <|
            \_ ->
                Api.handleResumeResponse (Http.BadStatus_ (metadata 501) "{}")
                    |> isResumeUnavailable
                    |> Expect.equal True
        , test "maps an unknown resume launch outcome distinctly" <|
            \_ ->
                Api.handleResumeResponse
                    (Http.BadStatus_
                        (metadata 409)
                        "{\"error\":{\"code\":\"resume_claim_unknown\",\"message\":\"resume claim outcome is unknown\"}}"
                    )
                    |> isResumeOutcomeUnknown
                    |> Expect.equal True
        , test "maps an unknown instruction launch outcome distinctly" <|
            \_ ->
                Api.handleInstructionResponse
                    (Http.BadStatus_
                        (metadata 409)
                        "{\"error\":{\"code\":\"resume_launch_unknown\",\"message\":\"resume launch outcome is unknown\"}}"
                    )
                    |> isResumeOutcomeUnknown
                    |> Expect.equal True
        , test "keeps a normal task_not_resumable rejection distinct" <|
            \_ ->
                Api.handleInstructionResponse
                    (Http.BadStatus_
                        (metadata 409)
                        "{\"error\":{\"code\":\"task_not_resumable\",\"message\":\"task is not resumable\"}}"
                    )
                    |> isTaskNotResumable
                    |> Expect.equal True
        , test "maps a model override rejection to a default-model error" <|
            \_ ->
                Api.handleInstructionResponse
                    (Http.BadStatus_
                        (metadata 409)
                        "{\"error\":{\"code\":\"model_override_unavailable\",\"message\":\"model override is not supported by this runner\"}}"
                    )
                    |> isModelOverrideUnavailable
                    |> Expect.equal True
        , test "preserves invalid instruction details instead of reporting an invalid task ID" <|
            \_ ->
                case
                    Api.handleInstructionResponse
                        (Http.BadStatus_
                            (metadata 400)
                            "{\"error\":{\"code\":\"invalid_request\",\"message\":\"invalid model\"}}"
                        )
                of
                    Err (Api.InstructionRejected detail) ->
                        Expect.equal "The instruction was rejected: invalid model" detail

                    _ ->
                        Expect.fail "expected an instruction rejection"
        , test "maps an oversized instruction to a rejection" <|
            \_ ->
                case
                    Api.handleInstructionResponse
                        (Http.BadStatus_
                            (metadata 400)
                            "{\"error\":{\"code\":\"prompt_too_large\",\"message\":\"prompt is too large for the nspawn helper\"}}"
                        )
                of
                    Err (Api.InstructionRejected _) ->
                        Expect.pass

                    _ ->
                        Expect.fail "expected an instruction rejection"
        ]


acceptedTaskFixture : String
acceptedTaskFixture =
    """
    { "task_id": "task-new" }
    """


createSuite : Test
createSuite =
    describe "task creation"
        [ test "decodes the accepted task ID" <|
            \_ ->
                Decode.decodeString Api.decodeAcceptedTask acceptedTaskFixture
                    |> Expect.equal (Ok { taskId = "task-new" })
        , test "omits blank optional fields from the request" <|
            \_ ->
                Api.encodeTaskRequest { prompt = "do work", repository = Nothing, model = Nothing, resources = Nothing, attachments = [] }
                    |> Encode.encode 0
                    |> Expect.equal "{\"prompt\":\"do work\"}"
        , test "encodes resource overrides and omits blanks" <|
            \_ ->
                Api.encodeTaskRequest
                    { prompt = "do work"
                    , repository = Nothing
                    , model = Nothing
                    , resources =
                        Just
                            { cpu = Just 2
                            , memoryMiB = Nothing
                            , timeoutSeconds = Just 600
                            }

                    , attachments = []}
                    |> Encode.encode 0
                    |> Expect.equal "{\"prompt\":\"do work\",\"resources\":{\"cpu\":2,\"timeout_seconds\":600}}"
        , test "encodes a single resource override" <|
            \_ ->
                Api.encodeTaskRequest
                    { prompt = "do work"
                    , repository = Nothing
                    , model = Nothing
                    , resources =
                        Just
                            { cpu = Just 2
                            , memoryMiB = Nothing
                            , timeoutSeconds = Nothing
                            }

                    , attachments = []}
                    |> Encode.encode 0
                    |> Expect.equal "{\"prompt\":\"do work\",\"resources\":{\"cpu\":2}}"
        , test "maps a 500 to a backend error" <|
            \_ ->
                Api.handleStartTaskResponse (Http.BadStatus_ (metadata 500) "{\"error\":{\"code\":\"invalid_request\"}}")
                    |> Expect.equal (Err (Api.BackendError 500))
        , test "maps a client timeout to an unavailable backend" <|
            \_ ->
                Api.handleStartTaskResponse Http.Timeout_
                    |> isBackendUnavailable
                    |> Expect.equal True
        , test "maps a 400 to an invalid task request" <|
            \_ ->
                Api.handleStartTaskResponse (Http.BadStatus_ (metadata 400) "{}")
                    |> isInvalidTaskRequest
                    |> Expect.equal True
        , test "shows attachment error detail when provided" <|
            \_ ->
                Api.handleStartTaskResponse (Http.BadStatus_ (metadata 409) "{\"error\":{\"code\":\"attachments_model_unsupported\",\"message\":\"model unsupported\"}}")
                    |> Result.mapError Api.errorMessage
                    |> Expect.equal (Err "The attachment was rejected: model unsupported")
        , test "shows attachment HTTP status when detail is missing" <|
            \_ ->
                Api.handleStartTaskResponse (Http.BadStatus_ (metadata 413) "")
                    |> Result.mapError Api.errorMessage
                    |> Expect.equal (Err "The attachment was rejected (HTTP 413).")
        , test "shows attachment HTTP status when body is not JSON" <|
            \_ ->
                Api.handleStartTaskResponse (Http.BadStatus_ (metadata 413) "<html>too large</html>")
                    |> Result.mapError Api.errorMessage
                    |> Expect.equal (Err "The attachment was rejected (HTTP 413).")
        ]


taskIdSuite : Test
taskIdSuite =
    describe "task ID validation"
        [ test "accepts an ASCII task ID" <|
            \_ -> Expect.equal True (Api.isValidTaskId "task-123_example.v1")
        , test "rejects non-ASCII characters" <|
            \_ -> Expect.equal False (Api.isValidTaskId "task-é")
        , test "rejects dot segments" <|
            \_ ->
                Expect.equal ( False, False )
                    ( Api.isValidTaskId ".", Api.isValidTaskId ".." )
        , test "rejects a leading dot or dash" <|
            \_ ->
                Expect.equal ( False, False )
                    ( Api.isValidTaskId ".hidden", Api.isValidTaskId "-task" )
        , test "rejects an empty or oversized ID" <|
            \_ ->
                Expect.equal ( False, False )
                    ( Api.isValidTaskId "", Api.isValidTaskId (String.repeat 129 "a") )
        ]


metadata : Int -> Http.Metadata
metadata statusCode =
    { url = ""
    , statusCode = statusCode
    , statusText = ""
    , headers = Dict.empty
    }


isInvalidTaskRequest : Result Api.Error a -> Bool
isInvalidTaskRequest result =
    case result of
        Err Api.InvalidTaskRequest ->
            True

        _ ->
            False


isTaskNotFound : Result Api.Error a -> Bool
isTaskNotFound result =
    case result of
        Err Api.TaskNotFound ->
            True

        _ ->
            False


isTaskNotCancellable : Result Api.Error a -> Bool
isTaskNotCancellable result =
    case result of
        Err Api.TaskNotCancellable ->
            True

        _ ->
            False


isTaskNotResumable : Result Api.Error a -> Bool
isTaskNotResumable result =
    case result of
        Err Api.TaskNotResumable ->
            True

        _ ->
            False


isResumeUnavailable : Result Api.Error a -> Bool
isResumeUnavailable result =
    case result of
        Err Api.ResumeUnavailable ->
            True

        _ ->
            False


isResumeOutcomeUnknown : Result Api.Error a -> Bool
isResumeOutcomeUnknown result =
    case result of
        Err Api.ResumeOutcomeUnknown ->
            True

        _ ->
            False


isListingTooLarge : Result Api.Error a -> Bool
isListingTooLarge result =
    case result of
        Err Api.ListingTooLarge ->
            True

        _ ->
            False


isModelOverrideUnavailable : Result Api.Error a -> Bool
isModelOverrideUnavailable result =
    case result of
        Err Api.ModelOverrideUnavailable ->
            True

        _ ->
            False


isBackendUnavailable : Result Api.Error a -> Bool
isBackendUnavailable result =
    case result of
        Err Api.BackendUnavailable ->
            True

        _ ->
            False


isInvalidResponse : Result Api.Error a -> Bool
isInvalidResponse result =
    case result of
        Err Api.InvalidResponse ->
            True

        _ ->
            False


isInvalidTaskId : Result Api.Error a -> Bool
isInvalidTaskId result =
    case result of
        Err Api.InvalidTaskId ->
            True

        _ ->
            False


isCursorExpired : Result Api.Error a -> Bool
isCursorExpired result =
    case result of
        Err Api.CursorExpired ->
            True

        _ ->
            False


isLogCursorExpired : Result Api.Error a -> Bool
isLogCursorExpired result =
    case result of
        Err Api.LogCursorExpired ->
            True

        _ ->
            False


errorSuite : Test
errorSuite =
    describe "error messages"
        [ test "maps not found and backend statuses" <|
            \_ ->
                Expect.equal
                    ( Api.TaskNotFound, Api.BackendUnavailable, Api.BackendError 500 )
                    ( Api.errorForStatus 404
                    , Api.errorForStatus 502
                    , Api.errorForStatus 500
                    )
        , test "distinguishes not found from unavailable" <|
            \_ ->
                Expect.equal
                    ( "Task not found. Check the task ID."
                    , "The API is unavailable."
                    )
                    ( Api.errorMessage Api.TaskNotFound
                    , Api.errorMessage Api.BackendUnavailable
                    )
        , test "keeps a 404 with a non-JSON body as task not found" <|
            \_ ->
                Api.handleResponse (Http.BadStatus_ (metadata 404) "not json")
                    |> isTaskNotFound
                    |> Expect.equal True
        , test "maps a network failure to backend unavailable" <|
            \_ ->
                Api.handleResponse Http.NetworkError_
                    |> isBackendUnavailable
                    |> Expect.equal True
        , test "keeps the detail 400 as an invalid task ID" <|
            \_ ->
                Api.handleResponse (Http.BadStatus_ (metadata 400) "{}")
                    |> isInvalidTaskId
                    |> Expect.equal True
        , test "maps a list 400 to an expired cursor" <|
            \_ ->
                Api.handleSessionsResponse (Http.BadStatus_ (metadata 400) "{}")
                    |> isCursorExpired
                    |> Expect.equal True
        , test "maps malformed success JSON to invalid response" <|
            \_ ->
                Api.handleResponse (Http.GoodStatus_ (metadata 200) "{")
                    |> isInvalidResponse
                    |> Expect.equal True
        , test "accepts a valid 200 body" <|
            \_ ->
                case Api.handleResponse (Http.GoodStatus_ (metadata 200) fixture) of
                    Ok detail ->
                        Expect.equal "task-example" detail.session.taskId

                    Err _ ->
                        Expect.fail "a valid 200 body was rejected"
        , test "preserves an unlisted backend error status" <|
            \_ ->
                case Api.handleResponse (Http.BadStatus_ (metadata 500) "{}") of
                    Err (Api.BackendError 500) ->
                        Expect.pass

                    _ ->
                        Expect.fail "a 500 was not preserved"
        ]


workspaceListingFixture : String
workspaceListingFixture =
    """
    {
      "entries": [
        { "name": "src", "path": "src", "kind": "directory", "size": null },
        { "name": "README.md", "path": "README.md", "kind": "file", "size": 12 }
      ]
    }
    """


workspaceFileFixture : String
workspaceFileFixture =
    """
    { "path": "README.md", "content": "# hello", "size": 7 }
    """


workspaceSuite : Test
workspaceSuite =
    describe "workspace editing"
        [ test "builds workspace URLs" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "/api/v1/tasks/task-one/files?path=src" (Api.workspaceFilesUrl "task-one" "src")
                    , \_ -> Expect.equal "/api/v1/tasks/task-one/file?path=README.md" (Api.workspaceFileUrl "task-one" "README.md")
                    , \_ -> Expect.equal "/api/v1/tasks/task-one/file" (Api.workspaceFileSaveUrl "task-one")
                    ]
                    ()
        , test "decodes a directory listing" <|
            \_ ->
                Decode.decodeString Api.decodeWorkspaceListing workspaceListingFixture
                    |> Result.map (\listing -> List.map .kind listing.entries)
                    |> Expect.equal (Ok [ Api.WorkspaceDirectoryEntry, Api.WorkspaceFileEntry ])
        , test "decodes a workspace file" <|
            \_ ->
                Decode.decodeString Api.decodeWorkspaceFile workspaceFileFixture
                    |> Result.map .content
                    |> Expect.equal (Ok "# hello")
        , test "maps a file conflict" <|
            \_ ->
                Api.handleSaveFileResponse (Http.BadStatus_ (metadata 409) "{\"error\":{\"code\":\"file_conflict\"}}")
                    |> isFileConflict
                    |> Expect.equal True
        , test "maps a non-editable workspace" <|
            \_ ->
                Api.handleWorkspaceResponse (Http.BadStatus_ (metadata 409) "{\"error\":{\"code\":\"workspace_not_editable\"}}")
                    |> isWorkspaceNotEditable
                    |> Expect.equal True
        , test "maps a large file" <|
            \_ ->
                Api.handleWorkspaceFileResponse (Http.BadStatus_ (metadata 413) "{}")
                    |> isFileTooLarge
                    |> Expect.equal True
        , test "maps a directory limit separately from a large file" <|
            \_ ->
                Api.handleWorkspaceResponse
                    (Http.BadStatus_ (metadata 413) "{\"error\":{\"code\":\"listing_too_large\",\"message\":\"directory has too many entries\"}}")
                    |> isListingTooLarge
                    |> Expect.equal True
        ]


isFileConflict : Result Api.Error a -> Bool
isFileConflict result =
    case result of
        Err Api.FileConflict ->
            True

        _ ->
            False


isWorkspaceNotEditable : Result Api.Error a -> Bool
isWorkspaceNotEditable result =
    case result of
        Err Api.WorkspaceNotEditable ->
            True

        _ ->
            False


isFileTooLarge : Result Api.Error a -> Bool
isFileTooLarge result =
    case result of
        Err Api.FileTooLarge ->
            True

        _ ->
            False
