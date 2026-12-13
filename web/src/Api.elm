module Api exposing
    ( AcceptedTask
    , Attempt
    , CancelTask
    , Client
    , Error(..)
    , LogEntry
    , LogsPage
    , Resources
    , ResumeTask
    , SessionDetail
    , TaskRequest
    , SessionInfo
    , SessionSummary
    , SessionsPage
    , cancelTask
    , cancelUrl
    , currentAttempt
    , decodeAcceptedTask
    , decodeCancelTask
    , decodeLogsPage
    , decodeResumeTask
    , decodeSessionDetail
    , decodeSessionsPage
    , encodeTaskRequest
    , errorForStatus
    , errorMessage
    , fetchLogs
    , fetchSession
    , fetchSessions
    , handleCancelResponse
    , handleLogsResponse
    , handleResumeResponse
    , handleResponse
    , handleStartTaskResponse
    , handleSessionsResponse
    , logsUrl
    , sessionsUrl
    , isValidTaskId
    , resumeTask
    , resumeUrl
    , startTask
    )

import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Url.Builder


type alias Client =
    { label : String }


type alias SessionInfo =
    { taskId : String
    , createdAt : String
    , updatedAt : String
    , state : String
    , prompt : String
    , repository : Maybe String
    , client : Client
    }


type alias Attempt =
    { attemptId : String
    , state : String
    , step : Maybe String
    , startedAt : Maybe String
    , finishedAt : Maybe String
    }


type alias SessionDetail =
    { session : SessionInfo
    , attempts : List Attempt
    , changedFiles : List String
    , logCursor : String
    }


type alias SessionSummary =
    { taskId : String
    , createdAt : String
    , updatedAt : String
    , state : String
    , promptExcerpt : String
    , repository : Maybe String
    , client : Client
    }


type alias SessionsPage =
    { items : List SessionSummary
    , nextCursor : Maybe String
    }


type alias LogEntry =
    { seq : Int
    , ts : String
    , stream : String
    , level : String
    , message : String
    }


type alias LogsPage =
    { entries : List LogEntry
    , nextCursor : String
    }


type alias CancelTask =
    { taskId : String
    , attemptId : String
    , state : String
    }


type alias ResumeTask =
    { taskId : String
    , attemptId : String
    , state : String
    }


type alias Resources =
    { cpu : Maybe Int
    , memoryMiB : Maybe Int
    , timeoutSeconds : Maybe Int
    }


type alias TaskRequest =
    { prompt : String
    , repository : Maybe String
    , model : Maybe String
    , resources : Maybe Resources
    }


type alias AcceptedTask =
    { taskId : String
    }


type Error
    = TaskNotFound
    | InvalidTaskId
    | TaskNotCancellable
    | TaskNotResumable
    | ResumeUnavailable
    | InvalidTaskRequest
    | BackendError Int
    | BackendUnavailable
    | InvalidResponse
    | CursorExpired
    | LogCursorExpired


fetchSession : String -> (Result Error SessionDetail -> msg) -> Cmd msg
fetchSession taskId toMsg =
    Http.get
        { url = "/api/v1/sessions/" ++ taskId
        , expect = Http.expectStringResponse toMsg handleResponse
        }


fetchSessions : Maybe String -> (Result Error SessionsPage -> msg) -> Cmd msg
fetchSessions cursor toMsg =
    Http.get
        { url = sessionsUrl cursor
        , expect = Http.expectStringResponse toMsg handleSessionsResponse
        }


sessionsUrl : Maybe String -> String
sessionsUrl cursor =
    Url.Builder.absolute [ "api", "v1", "sessions" ] <|
        Url.Builder.int "limit" 50
            :: (case cursor of
                    Nothing ->
                        []

                    Just value ->
                        [ Url.Builder.string "cursor" value ]
               )


fetchLogs : String -> Maybe String -> (Result Error LogsPage -> msg) -> Cmd msg
fetchLogs taskId since toMsg =
    Http.get
        { url = logsUrl taskId since
        , expect = Http.expectStringResponse toMsg handleLogsResponse
        }


logsUrl : String -> Maybe String -> String
logsUrl taskId since =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "logs" ] <|
        Url.Builder.int "limit" 100
            :: (case since of
                    Nothing ->
                        []

                    Just value ->
                        [ Url.Builder.string "since" value ]
               )


cancelTask : String -> (Result Error CancelTask -> msg) -> Cmd msg
cancelTask taskId toMsg =
    Http.post
        { url = cancelUrl taskId
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleCancelResponse
        }


cancelUrl : String -> String
cancelUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "cancel" ] []


resumeTask : String -> (Result Error ResumeTask -> msg) -> Cmd msg
resumeTask taskId toMsg =
    Http.post
        { url = resumeUrl taskId
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleResumeResponse
        }


resumeUrl : String -> String
resumeUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "resume" ] []


startTask : TaskRequest -> (Result Error AcceptedTask -> msg) -> Cmd msg
startTask request toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = "/api/v1/tasks"
        , body = Http.jsonBody (encodeTaskRequest request)
        , expect = Http.expectStringResponse toMsg handleStartTaskResponse
        , timeout = Just 200000
        , tracker = Nothing
        }


encodeTaskRequest : TaskRequest -> Encode.Value
encodeTaskRequest request =
    Encode.object
        ([ ( "prompt", Encode.string request.prompt ) ]
            ++ optionalField "repository" request.repository
            ++ optionalField "model" request.model
            ++ optionalResources request.resources
        )


optionalResources : Maybe Resources -> List ( String, Encode.Value )
optionalResources maybeResources =
    case maybeResources of
        Nothing ->
            []

        Just resources ->
            [ ( "resources",
                Encode.object
                    (optionalInt "cpu" resources.cpu
                        ++ optionalInt "memory_mib" resources.memoryMiB
                        ++ optionalInt "timeout_seconds" resources.timeoutSeconds
                    )
              )
            ]


optionalInt : String -> Maybe Int -> List ( String, Encode.Value )
optionalInt name value =
    case value of
        Just intValue ->
            [ ( name, Encode.int intValue ) ]

        Nothing ->
            []


optionalField : String -> Maybe String -> List ( String, Encode.Value )
optionalField name value =
    case value of
        Just textValue ->
            [ ( name, Encode.string textValue ) ]

        Nothing ->
            []


handleStartTaskResponse : Http.Response String -> Result Error AcceptedTask
handleStartTaskResponse =
    responseResult errorForStartTaskStatus decodeAcceptedTask


handleResponse : Http.Response String -> Result Error SessionDetail
handleResponse =
    responseResult errorForStatus decodeSessionDetail


handleCancelResponse : Http.Response String -> Result Error CancelTask
handleCancelResponse =
    responseResult errorForCancelStatus decodeCancelTask


handleResumeResponse : Http.Response String -> Result Error ResumeTask
handleResumeResponse =
    responseResult errorForResumeStatus decodeResumeTask


handleSessionsResponse : Http.Response String -> Result Error SessionsPage
handleSessionsResponse =
    responseResult errorForSessionsStatus decodeSessionsPage


handleLogsResponse : Http.Response String -> Result Error LogsPage
handleLogsResponse =
    responseResult errorForLogsStatus decodeLogsPage


responseResult : (Int -> Error) -> Decoder a -> Http.Response String -> Result Error a
responseResult statusError decoder response =
    case response of
        Http.BadUrl_ _ ->
            Err InvalidResponse

        Http.Timeout_ ->
            Err BackendUnavailable

        Http.NetworkError_ ->
            Err BackendUnavailable

        Http.BadStatus_ metadata _ ->
            Err (statusError metadata.statusCode)

        Http.GoodStatus_ _ body ->
            Decode.decodeString decoder body
                |> Result.mapError (always InvalidResponse)


errorForCancelStatus : Int -> Error
errorForCancelStatus status =
    if status == 409 then
        TaskNotCancellable

    else
        errorForStatus status


errorForResumeStatus : Int -> Error
errorForResumeStatus status =
    if status == 409 then
        TaskNotResumable

    else if status == 501 then
        ResumeUnavailable

    else
        errorForStatus status


errorForStartTaskStatus : Int -> Error
errorForStartTaskStatus status =
    if status == 400 then
        InvalidTaskRequest

    else
        errorForStatus status


errorForSessionsStatus : Int -> Error
errorForSessionsStatus status =
    if status == 400 then
        CursorExpired

    else
        errorForStatus status


errorForLogsStatus : Int -> Error
errorForLogsStatus status =
    if status == 400 then
        LogCursorExpired

    else
        errorForStatus status

decodeCancelTask : Decoder CancelTask
decodeCancelTask =
    Decode.map3 CancelTask
        (Decode.field "task_id" Decode.string)
        (Decode.field "attempt_id" Decode.string)
        (Decode.field "state" Decode.string)


decodeAcceptedTask : Decoder AcceptedTask
decodeAcceptedTask =
    Decode.map AcceptedTask (Decode.field "task_id" Decode.string)


decodeResumeTask : Decoder ResumeTask
decodeResumeTask =
    Decode.map3 ResumeTask
        (Decode.field "task_id" Decode.string)
        (Decode.field "attempt_id" Decode.string)
        (Decode.field "state" Decode.string)


decodeSessionDetail : Decoder SessionDetail
decodeSessionDetail =
    Decode.map4 SessionDetail
        (Decode.field "session" decodeSessionInfo)
        (Decode.field "attempts" (Decode.list decodeAttempt))
        (Decode.field "changed_files" (Decode.list Decode.string))
        (Decode.field "log_cursor" Decode.string)


decodeSessionsPage : Decoder SessionsPage
decodeSessionsPage =
    Decode.map2 SessionsPage
        (Decode.field "items" (Decode.list decodeSessionSummary))
        (Decode.field "next_cursor" (Decode.maybe Decode.string))


decodeLogsPage : Decoder LogsPage
decodeLogsPage =
    Decode.map2 LogsPage
        (Decode.field "entries" (Decode.list decodeLogEntry))
        (Decode.field "next_cursor" Decode.string)


decodeLogEntry : Decoder LogEntry
decodeLogEntry =
    Decode.map5 LogEntry
        (Decode.field "seq" Decode.int)
        (Decode.field "ts" Decode.string)
        (Decode.field "stream" Decode.string)
        (Decode.field "level" Decode.string)
        (Decode.field "message" Decode.string)


decodeSessionSummary : Decoder SessionSummary
decodeSessionSummary =
    Decode.map7 SessionSummary
        (Decode.field "task_id" Decode.string)
        (Decode.field "created_at" Decode.string)
        (Decode.field "updated_at" Decode.string)
        (Decode.field "state" Decode.string)
        (Decode.field "prompt_excerpt" Decode.string)
        (Decode.maybe (Decode.field "repository" Decode.string))
        (Decode.field "client" decodeClient)


decodeSessionInfo : Decoder SessionInfo
decodeSessionInfo =
    Decode.map7 SessionInfo
        (Decode.field "task_id" Decode.string)
        (Decode.field "created_at" Decode.string)
        (Decode.field "updated_at" Decode.string)
        (Decode.field "state" Decode.string)
        (Decode.field "prompt" Decode.string)
        (Decode.maybe (Decode.field "repository" Decode.string))
        (Decode.field "client" decodeClient)


decodeClient : Decoder Client
decodeClient =
    Decode.map Client (Decode.field "label" Decode.string)


decodeAttempt : Decoder Attempt
decodeAttempt =
    Decode.map5 Attempt
        (Decode.field "attempt_id" Decode.string)
        (Decode.field "state" Decode.string)
        (Decode.maybe (Decode.field "step" Decode.string))
        (Decode.maybe (Decode.field "started_at" Decode.string))
        (Decode.maybe (Decode.field "finished_at" Decode.string))


currentAttempt : SessionDetail -> Maybe Attempt
currentAttempt detail =
    List.head (List.reverse detail.attempts)


isValidTaskId : String -> Bool
isValidTaskId taskId =
    let
        length =
            String.length taskId

        first =
            String.uncons taskId

        validCharacter character =
            isAsciiAlphaNumeric character || character == '-' || character == '_' || character == '.'

        isAsciiAlphaNumeric character =
            (character >= 'a' && character <= 'z')
                || (character >= 'A' && character <= 'Z')
                || (character >= '0' && character <= '9')
    in
    length > 0
        && length <= 128
        && taskId /= "."
        && taskId /= ".."
        && (case first of
                Just ( firstCharacter, _ ) ->
                    isAsciiAlphaNumeric firstCharacter || firstCharacter == '_'

                Nothing ->
                    False
           )
        && String.all validCharacter taskId


errorForStatus : Int -> Error
errorForStatus status =
    if status == 404 then
        TaskNotFound

    else if status == 400 then
        InvalidTaskId

    else if status == 502 || status == 503 then
        BackendUnavailable

    else
        BackendError status


errorMessage : Error -> String
errorMessage error =
    case error of
        TaskNotFound ->
            "Task not found. Check the task ID."

        InvalidTaskId ->
            "Invalid task ID. Use letters, digits, dot, dash, or underscore."

        TaskNotCancellable ->
            "The task is no longer cancellable. Refresh the task."

        TaskNotResumable ->
            "The task cannot be resumed. Refresh the task or check its workspace and session."

        ResumeUnavailable ->
            "The current runner does not support resume."

        InvalidTaskRequest ->
            "The task request was rejected. Check the prompt, repository, model, and resources."

        BackendError status ->
            "The API returned HTTP " ++ String.fromInt status ++ "."

        BackendUnavailable ->
            "The API is unavailable."

        InvalidResponse ->
            "The API returned an unexpected response."

        CursorExpired ->
            "The session page cursor is no longer valid. Refresh the list."

        LogCursorExpired ->
            "The log cursor is no longer valid. Reload the logs."
