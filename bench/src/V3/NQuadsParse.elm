module V3.NQuadsParse exposing (parse)

{-| Delimiter-first bulk slicing parser.

Finds closing delimiters (>, ") with a lightweight scan, then extracts
content with a single String.slice. Escape processing is deferred to a
post-pass that only runs when the content contains a backslash.
-}

import JsonLd.Rdf exposing (Dataset, Quad, Term(..), rdfLangString, xsdString)


type alias Line =
    { raw : String
    , len : Int
    }


newLine : String -> Line
newLine str =
    { raw = str, len = String.length str }


parse : String -> Result String Dataset
parse input =
    input
        |> String.lines
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( lineNum, lineStr ) ->
                let
                    trimmed : String
                    trimmed =
                        String.trim lineStr
                in
                if trimmed == "" || String.startsWith "#" trimmed then
                    Nothing

                else
                    Just ( lineNum + 1, trimmed )
            )
        |> parseLines []


parseLines : List Quad -> List ( Int, String ) -> Result String Dataset
parseLines acc lines =
    case lines of
        [] ->
            Ok (List.reverse acc)

        ( lineNum, lineStr ) :: rest ->
            case parseLine lineStr of
                Ok quad ->
                    parseLines (quad :: acc) rest

                Err msg ->
                    Err ("Line " ++ String.fromInt lineNum ++ ": " ++ msg)


parseLine : String -> Result String Quad
parseLine lineStr =
    let
        line : Line
        line =
            newLine lineStr
    in
    parseSubject line 0
        |> Result.andThen
            (\( subject, pos1 ) ->
                skipSpaces line pos1
                    |> parsePredicate line
                    |> Result.andThen
                        (\( predicate, pos2 ) ->
                            skipSpaces line pos2
                                |> parseObject line
                                |> Result.andThen
                                    (\( object, pos3 ) ->
                                        parseGraphAndDot line (skipSpaces line pos3) subject predicate object
                                    )
                        )
            )


parseGraphAndDot : Line -> Int -> Term -> String -> Term -> Result String Quad
parseGraphAndDot line pos subject predicate object =
    if at line pos == "." then
        Ok { subject = subject, predicate = predicate, object = object, graph = Nothing }

    else
        parseGraphLabel line pos
            |> Result.andThen
                (\( graph, pos2 ) ->
                    if at line (skipSpaces line pos2) == "." then
                        Ok { subject = subject, predicate = predicate, object = object, graph = Just graph }

                    else
                        Err "Expected '.' at end of quad"
                )


parseSubject : Line -> Int -> Result String ( Term, Int )
parseSubject line pos =
    if at line pos == "<" then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if at2 line pos == "_:" then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected IRI or blank node at position " ++ String.fromInt pos)


parsePredicate : Line -> Int -> Result String ( String, Int )
parsePredicate line pos =
    if at line pos == "<" then
        parseIriRef line pos

    else
        Err ("Expected IRI predicate at position " ++ String.fromInt pos)


parseObject : Line -> Int -> Result String ( Term, Int )
parseObject line pos =
    let
        c : String
        c =
            at line pos
    in
    if c == "<" then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if at2 line pos == "_:" then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else if c == "\"" then
        parseLiteral line pos

    else
        Err ("Expected IRI, blank node, or literal at position " ++ String.fromInt pos)


parseGraphLabel : Line -> Int -> Result String ( Term, Int )
parseGraphLabel line pos =
    if at line pos == "<" then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if at2 line pos == "_:" then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected graph label at position " ++ String.fromInt pos)



-- IRI: find closing '>', bulk slice, post-process escapes only if needed


parseIriRef : Line -> Int -> Result String ( String, Int )
parseIriRef line pos =
    case findClosingAngle line (pos + 1) of
        Just endPos ->
            let
                content : String
                content =
                    String.slice (pos + 1) endPos line.raw
            in
            if String.contains "\\" content then
                processIriEscapes (String.toList content) []
                    |> Result.map (\s -> ( s, endPos + 1 ))

            else
                Ok ( content, endPos + 1 )

        Nothing ->
            Err "Unterminated IRI"


findClosingAngle : Line -> Int -> Maybe Int
findClosingAngle line pos =
    if pos >= line.len then
        Nothing

    else
        let
            c : String
            c =
                at line pos
        in
        if c == ">" then
            Just pos

        else if c == "\\" then
            findClosingAngle line (pos + 2)

        else
            findClosingAngle line (pos + 1)



-- BLANK NODE: find end of label, bulk slice


parseBlankNodeLabel : Line -> Int -> Result String ( String, Int )
parseBlankNodeLabel line startPos =
    let
        endPos : Int
        endPos =
            findEndOfBlankNodeLabel line startPos
    in
    if endPos == startPos then
        Err "Empty blank node label"

    else
        Ok ( String.slice startPos endPos line.raw, endPos )


findEndOfBlankNodeLabel : Line -> Int -> Int
findEndOfBlankNodeLabel line pos =
    if pos >= line.len then
        pos

    else if isBlankNodeCharStr (at line pos) then
        findEndOfBlankNodeLabel line (pos + 1)

    else
        pos


isBlankNodeCharStr : String -> Bool
isBlankNodeCharStr c =
    (c >= "a" && c <= "z")
        || (c >= "A" && c <= "Z")
        || (c >= "0" && c <= "9")
        || c == "_"
        || c == "-"
        || c == "."



-- LITERAL: find unescaped closing quote, bulk slice, post-process escapes only if needed


parseLiteral : Line -> Int -> Result String ( Term, Int )
parseLiteral line pos =
    case findUnescapedQuote line (pos + 1) of
        Just endPos ->
            let
                content : String
                content =
                    String.slice (pos + 1) endPos line.raw

                valueResult : Result String String
                valueResult =
                    if String.contains "\\" content then
                        processStringEscapes (String.toList content) []

                    else
                        Ok content

                pos2 : Int
                pos2 =
                    endPos + 1
            in
            valueResult
                |> Result.andThen
                    (\value ->
                        if at2 line pos2 == "^^" then
                            parseIriRef line (pos2 + 2)
                                |> Result.map
                                    (\( datatype, pos3 ) ->
                                        ( LiteralTerm { value = value, datatype = datatype, language = Nothing }, pos3 )
                                    )

                        else if at line pos2 == "@" then
                            parseLangTag line (pos2 + 1)
                                |> Result.map
                                    (\( lang, pos3 ) ->
                                        ( LiteralTerm { value = value, datatype = rdfLangString, language = Just lang }, pos3 )
                                    )

                        else
                            Ok ( LiteralTerm { value = value, datatype = xsdString, language = Nothing }, pos2 )
                    )

        Nothing ->
            Err "Unterminated literal string"


findUnescapedQuote : Line -> Int -> Maybe Int
findUnescapedQuote line pos =
    if pos >= line.len then
        Nothing

    else
        let
            c : String
            c =
                at line pos
        in
        if c == "\"" then
            Just pos

        else if c == "\\" then
            findUnescapedQuote line (pos + 2)

        else
            findUnescapedQuote line (pos + 1)



-- LANGUAGE TAG


parseLangTag : Line -> Int -> Result String ( String, Int )
parseLangTag line startPos =
    let
        endPos : Int
        endPos =
            findEndOfLangTag line startPos
    in
    if endPos == startPos then
        Err "Empty language tag"

    else
        Ok ( String.slice startPos endPos line.raw, endPos )


findEndOfLangTag : Line -> Int -> Int
findEndOfLangTag line pos =
    if pos >= line.len then
        pos

    else if isLangTagCharStr (at line pos) then
        findEndOfLangTag line (pos + 1)

    else
        pos


isLangTagCharStr : String -> Bool
isLangTagCharStr c =
    (c >= "a" && c <= "z")
        || (c >= "A" && c <= "Z")
        || (c >= "0" && c <= "9")
        || c == "-"



-- WHITESPACE


skipSpaces : Line -> Int -> Int
skipSpaces line pos =
    if pos >= line.len then
        pos

    else
        let
            c : String
            c =
                at line pos
        in
        if c == " " || c == "\t" then
            skipSpaces line (pos + 1)

        else
            pos



-- CHARACTER ACCESS (no toList/head/withDefault overhead)


at : Line -> Int -> String
at line pos =
    String.slice pos (pos + 1) line.raw


at2 : Line -> Int -> String
at2 line pos =
    String.slice pos (pos + 2) line.raw



-- ESCAPE POST-PROCESSING (only runs when content contains backslash)


processIriEscapes : List Char -> List Char -> Result String String
processIriEscapes chars acc =
    case chars of
        [] ->
            Ok (String.fromList (List.reverse acc))

        '\\' :: 'u' :: rest ->
            takeHex 4 rest
                |> Result.andThen
                    (\( code, remaining ) ->
                        processIriEscapes remaining (Char.fromCode code :: acc)
                    )

        '\\' :: 'U' :: rest ->
            takeHex 8 rest
                |> Result.andThen
                    (\( code, remaining ) ->
                        processIriEscapes remaining (Char.fromCode code :: acc)
                    )

        '\\' :: c :: _ ->
            Err ("Expected 'u' or 'U' after '\\' in IRI, got: " ++ String.fromChar c)

        '\\' :: [] ->
            Err "Unterminated unicode escape"

        c :: rest ->
            processIriEscapes rest (c :: acc)


processStringEscapes : List Char -> List Char -> Result String String
processStringEscapes chars acc =
    case chars of
        [] ->
            Ok (String.fromList (List.reverse acc))

        '\\' :: 'n' :: rest ->
            processStringEscapes rest ('\n' :: acc)

        '\\' :: 'r' :: rest ->
            processStringEscapes rest ('\u{000D}' :: acc)

        '\\' :: 't' :: rest ->
            processStringEscapes rest ('\t' :: acc)

        '\\' :: '\\' :: rest ->
            processStringEscapes rest ('\\' :: acc)

        '\\' :: '"' :: rest ->
            processStringEscapes rest ('"' :: acc)

        '\\' :: 'b' :: rest ->
            processStringEscapes rest ('\u{0008}' :: acc)

        '\\' :: 'f' :: rest ->
            processStringEscapes rest ('\u{000C}' :: acc)

        '\\' :: 'u' :: rest ->
            takeHex 4 rest
                |> Result.andThen
                    (\( code, remaining ) ->
                        processStringEscapes remaining (Char.fromCode code :: acc)
                    )

        '\\' :: 'U' :: rest ->
            takeHex 8 rest
                |> Result.andThen
                    (\( code, remaining ) ->
                        processStringEscapes remaining (Char.fromCode code :: acc)
                    )

        '\\' :: c :: _ ->
            Err ("Unknown escape: \\" ++ String.fromChar c)

        '\\' :: [] ->
            Err "Unterminated escape sequence"

        c :: rest ->
            processStringEscapes rest (c :: acc)


takeHex : Int -> List Char -> Result String ( Int, List Char )
takeHex count chars =
    let
        hexChars : List Char
        hexChars =
            List.take count chars

        rest : List Char
        rest =
            List.drop count chars
    in
    if List.length hexChars /= count then
        Err "Not enough hex digits"

    else
        let
            hexStr : String
            hexStr =
                String.fromList hexChars
        in
        case hexStringToInt hexStr of
            Just n ->
                Ok ( n, rest )

            Nothing ->
                Err ("Invalid hex: " ++ hexStr)


hexStringToInt : String -> Maybe Int
hexStringToInt str =
    str
        |> String.toLower
        |> String.toList
        |> List.foldl
            (\c a ->
                a
                    |> Maybe.andThen
                        (\n ->
                            hexCharValue c |> Maybe.map (\v -> n * 16 + v)
                        )
            )
            (Just 0)


hexCharValue : Char -> Maybe Int
hexCharValue c =
    let
        code : Int
        code =
            Char.toCode c
    in
    if code >= 0x30 && code <= 0x39 then
        Just (code - 0x30)

    else if code >= 0x61 && code <= 0x66 then
        Just (code - 0x61 + 10)

    else
        Nothing
