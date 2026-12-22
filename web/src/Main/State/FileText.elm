module Main.State.FileText exposing (..)


type LineEndingStyle
    = UnixLineEndings
    | WindowsLineEndings
    | MixedLineEndings


hasMixedLineEndings : String -> Bool
hasMixedLineEndings value =
    lineEndingStyle value == MixedLineEndings


lineEndingStyle : String -> LineEndingStyle
lineEndingStyle value =
    let
        crlf =
            occurrenceCount "\r\n" value

        lf =
            occurrenceCount "\n" value

        cr =
            occurrenceCount "\r" value
    in
    if crlf > 0 && lf == crlf && cr == crlf then
        WindowsLineEndings

    else if cr == 0 then
        UnixLineEndings

    else
        MixedLineEndings


occurrenceCount : String -> String -> Int
occurrenceCount needle haystack =
    max 0 (List.length (String.split needle haystack) - 1)


normalizeNewlines : String -> String
normalizeNewlines value =
    String.replace "\r" "\n" (String.replace "\r\n" "\n" value)


encodeDraftForSave : String -> String -> String
encodeDraftForSave baseline draft =
    case lineEndingStyle baseline of
        WindowsLineEndings ->
            String.join "\r\n" (String.split "\n" (normalizeNewlines draft))

        UnixLineEndings ->
            normalizeNewlines draft

        MixedLineEndings ->
            normalizeNewlines draft
