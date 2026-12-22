module Api exposing
    ( AcceptedTask
    , Attachment
    , AttachmentUpload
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
    , WorkspaceEntry
    , WorkspaceEntryKind(..)
    , WorkspaceFile
    , WorkspaceListing
    , SaveFile
    , cancelTask
    , cancelUrl
    , currentAttempt
    , decodeAcceptedTask
    , decodeCancelTask
    , decodeLogsPage
    , decodeResumeTask
    , decodeSessionDetail
    , decodeSessionsPage
    , decodeWorkspaceListing
    , decodeWorkspaceFile
    , encodeTaskRequest
    , errorForStatus
    , errorMessage
    , fetchLogs
    , fetchSession
    , fetchSessions
    , fetchWorkspace
    , fetchWorkspaceFile
    , handleCancelResponse
    , handleLogsResponse
    , handleResumeResponse
    , handleInstructionResponse
    , handleResponse
    , handleStartTaskResponse
    , handleSessionsResponse
    , handleWorkspaceResponse
    , handleWorkspaceFileResponse
    , handleSaveFileResponse
    , attachmentUrl
    , instructionUrl
    , logsUrl
    , sessionsUrl
    , isValidTaskId
    , resumeTask
    , resumeUrl
    , saveWorkspaceFile
    , sessionUrl
    , workspaceFilesUrl
    , workspaceFileSaveUrl
    , workspaceFileUrl
    , sendInstruction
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


type alias Attachment =
    { id : String
    , name : Maybe String
    , mediaType : String
    , size : Int
    , sha256 : String
    }


type alias AttachmentUpload =
    { name : Maybe String
    , mediaType : String
    , data : String
    }


type alias Attempt =
    { attemptId : String
    , state : String
    , step : Maybe String
    , prompt : Maybe String
    , startedAt : Maybe String
    , finishedAt : Maybe String
    , attachments : List Attachment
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
    , unfinishedCount : Int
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


type WorkspaceEntryKind
    = WorkspaceFileEntry
    | WorkspaceDirectoryEntry


type alias WorkspaceEntry =
    { name : String
    , path : String
    , kind : WorkspaceEntryKind
    , size : Maybe Int
    }


type alias WorkspaceListing =
    { entries : List WorkspaceEntry
    }


type alias WorkspaceFile =
    { path : String
    , content : String
    , size : Int
    }


type alias SaveFile =
    { path : String
    , size : Int
    }


type alias SaveFileRequest =
    { path : String
    , content : String
    , expectedContent : String
    }


type alias TaskRequest =
    { prompt : String
    , repository : Maybe String
    , model : Maybe String
    , resources : Maybe Resources
    , attachments : List AttachmentUpload
    }


type alias AcceptedTask =
    { taskId : String
    }


type Error
    = TaskNotFound
    | InvalidTaskId
    | TaskNotCancellable
    | TaskNotResumable
    | ResumeOutcomeUnknown
    | ResumeUnavailable
    | InvalidTaskRequest
    | InstructionRejected String
    | AttachmentRejected String
    | ModelOverrideUnavailable
    | BackendError Int
    | BackendUnavailable
    | InvalidResponse
    | CursorExpired
    | LogCursorExpired
    | WorkspaceNotEditable
    | FileConflict
    | FileTooLarge
    | ListingTooLarge
    | FileNotText
    | WorkspaceUnavailable


requestTimeout : Float
requestTimeout =
    30000


longRequestTimeout : Float
longRequestTimeout =
    200000


fetchSession : String -> (Result Error SessionDetail -> msg) -> Cmd msg
fetchSession taskId toMsg =
    Http.request
        { method = "GET"
        , headers = []
        , url = sessionUrl taskId
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


sessionUrl : String -> String
sessionUrl taskId =
    Url.Builder.absolute [ "api", "v1", "sessions", taskId ] []


fetchSessions : Maybe String -> (Result Error SessionsPage -> msg) -> Cmd msg
fetchSessions cursor toMsg =
    Http.request
        { method = "GET"
        , headers = []
        , url = sessionsUrl cursor
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleSessionsResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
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
    Http.request
        { method = "GET"
        , headers = []
        , url = logsUrl taskId since
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleLogsResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


logsUrl : String -> Maybe String -> String
logsUrl taskId since =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "logs" ] <|
        Url.Builder.int "limit" 1000
            :: (case since of
                    Nothing ->
                        []

                    Just value ->
                        [ Url.Builder.string "since" value ]
               )


cancelTask : String -> (Result Error CancelTask -> msg) -> Cmd msg
cancelTask taskId toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = cancelUrl taskId
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleCancelResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


cancelUrl : String -> String
cancelUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "cancel" ] []


resumeTask : String -> (Result Error ResumeTask -> msg) -> Cmd msg
resumeTask taskId toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = resumeUrl taskId
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleResumeResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


resumeUrl : String -> String
resumeUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "resume" ] []


sendInstruction : String -> String -> Maybe String -> List AttachmentUpload -> (Result Error ResumeTask -> msg) -> Cmd msg
sendInstruction taskId prompt model attachments toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = instructionUrl taskId
        , body =
            Http.jsonBody
                (Encode.object
                    (( "prompt", Encode.string prompt )
                        :: optionalField "model" model
                        ++ encodeAttachments attachments
                    )
                )
        , expect = Http.expectStringResponse toMsg handleInstructionResponse
        , timeout = Just longRequestTimeout
        , tracker = Nothing
        }


instructionUrl : String -> String
instructionUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "messages" ] []


fetchWorkspace : String -> String -> (Result Error WorkspaceListing -> msg) -> Cmd msg
fetchWorkspace taskId path toMsg =
    Http.request
        { method = "GET"
        , headers = []
        , url = workspaceFilesUrl taskId path
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleWorkspaceResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


fetchWorkspaceFile : String -> String -> (Result Error WorkspaceFile -> msg) -> Cmd msg
fetchWorkspaceFile taskId path toMsg =
    Http.request
        { method = "GET"
        , headers = []
        , url = workspaceFileUrl taskId path
        , body = Http.emptyBody
        , expect = Http.expectStringResponse toMsg handleWorkspaceFileResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


saveWorkspaceFile : String -> SaveFileRequest -> (Result Error SaveFile -> msg) -> Cmd msg
saveWorkspaceFile taskId request toMsg =
    Http.request
        { method = "PUT"
        , headers = []
        , url = workspaceFileSaveUrl taskId
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "path", Encode.string request.path )
                    , ( "content", Encode.string request.content )
                    , ( "expected_content", Encode.string request.expectedContent )
                    ]
                )
        , expect = Http.expectStringResponse toMsg handleSaveFileResponse
        , timeout = Just requestTimeout
        , tracker = Nothing
        }


workspaceFilesUrl : String -> String -> String
workspaceFilesUrl taskId path =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "files" ] <|
        if path == "" then
            []

        else
            [ Url.Builder.string "path" path ]


workspaceFileUrl : String -> String -> String
workspaceFileUrl taskId path =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "file" ] [ Url.Builder.string "path" path ]


workspaceFileSaveUrl : String -> String
workspaceFileSaveUrl taskId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "file" ] []


startTask : TaskRequest -> (Result Error AcceptedTask -> msg) -> Cmd msg
startTask request toMsg =
    Http.request
        { method = "POST"
        , headers = []
        , url = "/api/v1/tasks"
        , body = Http.jsonBody (encodeTaskRequest request)
        , expect = Http.expectStringResponse toMsg handleStartTaskResponse
        , timeout = Just longRequestTimeout
        , tracker = Nothing
        }


encodeTaskRequest : TaskRequest -> Encode.Value
encodeTaskRequest request =
    Encode.object
        ([ ( "prompt", Encode.string request.prompt ) ]
            ++ optionalField "repository" request.repository
            ++ optionalField "model" request.model
            ++ optionalResources request.resources
            ++ encodeAttachments request.attachments
        )


encodeAttachments : List AttachmentUpload -> List ( String, Encode.Value )
encodeAttachments attachments =
    if List.isEmpty attachments then
        []

    else
        [ ( "attachments", Encode.list encodeAttachmentUpload attachments ) ]


encodeAttachmentUpload : AttachmentUpload -> Encode.Value
encodeAttachmentUpload attachment =
    Encode.object
        (optionalField "name" attachment.name
            ++ [ ( "media_type", Encode.string attachment.mediaType )
               , ( "data", Encode.string attachment.data )
               ]
        )


attachmentUrl : String -> String -> String
attachmentUrl taskId attachmentId =
    Url.Builder.absolute [ "api", "v1", "tasks", taskId, "attachments", attachmentId ] []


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
    responseResultWithBody startErrorForStatus decodeAcceptedTask


startErrorForStatus : Int -> String -> Error
startErrorForStatus status body =
    let
        code =
            errorFieldFromBody "code" body

        detail =
            errorFieldFromBody "message" body
    in
    if isAttachmentError status code then
        AttachmentRejected (attachmentErrorText detail code status)

    else
        errorForStartTaskStatus status


isAttachmentError : Int -> String -> Bool
isAttachmentError status code =
    (status == 409 && (code == "attachments_model_unsupported" || code == "attachments_unavailable" || String.startsWith "attachment" code))
        || (status == 400 && (code == "invalid_attachment" || code == "too_many_attachments"))
        || status == 413
        || status == 415
        || status == 507


attachmentErrorText : String -> String -> Int -> String
attachmentErrorText detail code status =
    if String.isEmpty detail then
        "The attachment was rejected (HTTP "
            ++ String.fromInt status
            ++ (if String.isEmpty code then
                    ""

                else
                    " " ++ code
               )
            ++ ")."

    else
        "The attachment was rejected: " ++ detail


handleResponse : Http.Response String -> Result Error SessionDetail
handleResponse =
    responseResult errorForStatus decodeSessionDetail


handleCancelResponse : Http.Response String -> Result Error CancelTask
handleCancelResponse =
    responseResult errorForCancelStatus decodeCancelTask


handleResumeResponse : Http.Response String -> Result Error ResumeTask
handleResumeResponse =
    responseResultWithBody resumeErrorForStatus decodeResumeTask


resumeErrorForStatus : Int -> String -> Error
resumeErrorForStatus status body =
    let
        code =
            errorFieldFromBody "code" body
    in
    if status == 409 && isUnknownResumeCode code then
        ResumeOutcomeUnknown

    else
        errorForResumeStatus status


isUnknownResumeCode : String -> Bool
isUnknownResumeCode code =
    code == "resume_claim_unknown" || code == "resume_launch_unknown"


handleInstructionResponse : Http.Response String -> Result Error ResumeTask
handleInstructionResponse =
    responseResultWithBody instructionErrorForStatus decodeResumeTask


instructionErrorForStatus : Int -> String -> Error
instructionErrorForStatus status body =
    let
        code =
            errorFieldFromBody "code" body

        detail =
            errorFieldFromBody "message" body
    in
    if status == 409 && isUnknownResumeCode code then
        ResumeOutcomeUnknown

    else if status == 409 && code == "model_override_unavailable" then
        ModelOverrideUnavailable

    else if status == 400 && code == "invalid_request" then
        InstructionRejected
            (if String.isEmpty detail then
                "The instruction was rejected."

             else
                "The instruction was rejected: " ++ detail
            )

    else if isAttachmentError status code then
        AttachmentRejected (attachmentErrorText detail code status)

    else if status == 400 && code == "prompt_too_large" then
        InstructionRejected
            (if String.isEmpty detail then
                "The instruction is too large for this runner."

             else
                "The instruction was rejected: " ++ detail
            )

    else
        errorForResumeStatus status


errorFieldFromBody : String -> String -> String
errorFieldFromBody field body =
    Decode.decodeString
        (Decode.field "error" (Decode.field field Decode.string))
        body
        |> Result.withDefault ""


handleSessionsResponse : Http.Response String -> Result Error SessionsPage
handleSessionsResponse =
    responseResult errorForSessionsStatus decodeSessionsPage


handleLogsResponse : Http.Response String -> Result Error LogsPage
handleLogsResponse =
    responseResult errorForLogsStatus decodeLogsPage


handleWorkspaceResponse : Http.Response String -> Result Error WorkspaceListing
handleWorkspaceResponse response =
    workspaceResponse decodeWorkspaceListing response


handleWorkspaceFileResponse : Http.Response String -> Result Error WorkspaceFile
handleWorkspaceFileResponse response =
    workspaceResponse decodeWorkspaceFile response


handleSaveFileResponse : Http.Response String -> Result Error SaveFile
handleSaveFileResponse response =
    workspaceResponse decodeSaveFile response


workspaceResponse : Decoder a -> Http.Response String -> Result Error a
workspaceResponse =
    responseResultWithBody workspaceErrorForStatus


workspaceErrorForStatus : Int -> String -> Error
workspaceErrorForStatus status body =
    let
        code =
            errorFieldFromBody "code" body
    in
    if status == 409 && code == "file_conflict" then
        FileConflict

    else if status == 409 then
        WorkspaceNotEditable

    else if status == 413 && code == "listing_too_large" then
        ListingTooLarge

    else if status == 413 then
        FileTooLarge

    else if status == 400 && (code == "file_not_text" || code == "file_not_regular") then
        FileNotText

    else if status == 404 then
        WorkspaceUnavailable

    else if status == 502 || status == 503 then
        BackendUnavailable

    else
        BackendError status


responseResult : (Int -> Error) -> Decoder a -> Http.Response String -> Result Error a
responseResult statusError =
    responseResultWithBody (\status _ -> statusError status)


responseResultWithBody : (Int -> String -> Error) -> Decoder a -> Http.Response String -> Result Error a
responseResultWithBody statusError decoder response =
    case response of
        Http.BadUrl_ _ ->
            Err InvalidResponse

        Http.Timeout_ ->
            Err BackendUnavailable

        Http.NetworkError_ ->
            Err BackendUnavailable

        Http.BadStatus_ metadata body ->
            Err (statusError metadata.statusCode body)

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
    Decode.map3 SessionsPage
        (Decode.field "items" (Decode.list decodeSessionSummary))
        (Decode.field "next_cursor" (Decode.maybe Decode.string))
        (Decode.field "unfinished_count" Decode.int)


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


decodeWorkspaceListing : Decoder WorkspaceListing
decodeWorkspaceListing =
    Decode.map WorkspaceListing
        (Decode.field "entries" (Decode.list decodeWorkspaceEntry))


decodeWorkspaceEntry : Decoder WorkspaceEntry
decodeWorkspaceEntry =
    Decode.map4 WorkspaceEntry
        (Decode.field "name" Decode.string)
        (Decode.field "path" Decode.string)
        (Decode.field "kind" decodeWorkspaceEntryKind)
        (Decode.maybe (Decode.field "size" Decode.int))


decodeWorkspaceEntryKind : Decoder WorkspaceEntryKind
decodeWorkspaceEntryKind =
    Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "file" ->
                        Decode.succeed WorkspaceFileEntry

                    "directory" ->
                        Decode.succeed WorkspaceDirectoryEntry

                    _ ->
                        Decode.fail "unknown workspace entry kind"
            )


decodeWorkspaceFile : Decoder WorkspaceFile
decodeWorkspaceFile =
    Decode.map3 WorkspaceFile
        (Decode.field "path" Decode.string)
        (Decode.field "content" Decode.string)
        (Decode.field "size" Decode.int)


decodeSaveFile : Decoder SaveFile
decodeSaveFile =
    Decode.map2 SaveFile
        (Decode.field "path" Decode.string)
        (Decode.field "size" Decode.int)


decodeAttempt : Decoder Attempt
decodeAttempt =
    Decode.map7 Attempt
        (Decode.field "attempt_id" Decode.string)
        (Decode.field "state" Decode.string)
        (Decode.maybe (Decode.field "step" Decode.string))
        (Decode.maybe (Decode.field "prompt" Decode.string))
        (Decode.maybe (Decode.field "started_at" Decode.string))
        (Decode.maybe (Decode.field "finished_at" Decode.string))
        (Decode.oneOf [ Decode.field "attachments" (Decode.list decodeAttachment), Decode.succeed [] ])


decodeAttachment : Decoder Attachment
decodeAttachment =
    Decode.map5 Attachment
        (Decode.field "id" Decode.string)
        (Decode.maybe (Decode.field "name" Decode.string))
        (Decode.field "media_type" Decode.string)
        (Decode.field "size" Decode.int)
        (Decode.field "sha256" Decode.string)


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

        ResumeOutcomeUnknown ->
            "The follow-up or resume outcome is unknown. Refresh the task before trying again."

        ResumeUnavailable ->
            "The current runner does not support resume."

        InvalidTaskRequest ->
            "The task request was rejected. Check the prompt, repository, model, and resources."

        InstructionRejected detail ->
            detail

        AttachmentRejected detail ->
            detail

        ModelOverrideUnavailable ->
            "This runner does not support model overrides. Select the default model and try again."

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

        WorkspaceNotEditable ->
            "This task workspace cannot be edited. Only finished repository tasks are editable."

        FileConflict ->
            "The file changed since it was loaded. Reload it before saving."

        FileTooLarge ->
            "The file is too large to edit here."

        ListingTooLarge ->
            "The directory has too many entries to display."

        FileNotText ->
            "Only regular UTF-8 text files can be edited."

        WorkspaceUnavailable ->
            "The workspace or file is unavailable."
