module JsonLd.Internal.NQuads.Parse exposing (parse)

import JsonLd.Rdf exposing (Dataset, Quad, Term(..), rdfLangString, xsdString)


parse : String -> Result String Dataset
parse input =
    input
        |> String.lines
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( lineNum, line ) ->
                let
                    trimmed : String
                    trimmed =
                        String.trim line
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

        ( lineNum, line ) :: rest ->
            case parseLine line of
                Ok quad ->
                    parseLines (quad :: acc) rest

                Err msg ->
                    Err ("Line " ++ String.fromInt lineNum ++ ": " ++ msg)


parseLine : String -> Result String Quad
parseLine line =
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
                                        let
                                            pos4 : Int
                                            pos4 =
                                                skipSpaces line pos3
                                        in
                                        parseGraphAndDot line pos4 subject predicate object
                                    )
                        )
            )


parseGraphAndDot : String -> Int -> Term -> String -> Term -> Result String Quad
parseGraphAndDot line pos subject predicate object =
    if charAt line pos == '.' then
        Ok { subject = subject, predicate = predicate, object = object, graph = Nothing }

    else
        parseGraphLabel line pos
            |> Result.andThen
                (\( graph, pos2 ) ->
                    let
                        pos3 : Int
                        pos3 =
                            skipSpaces line pos2
                    in
                    if charAt line pos3 == '.' then
                        Ok { subject = subject, predicate = predicate, object = object, graph = Just graph }

                    else
                        Err "Expected '.' at end of quad"
                )


parseSubject : String -> Int -> Result String ( Term, Int )
parseSubject line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if String.startsWith "_:" (String.dropLeft pos line) then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected IRI or blank node at position " ++ String.fromInt pos)


parsePredicate : String -> Int -> Result String ( String, Int )
parsePredicate line pos =
    if charAt line pos == '<' then
        parseIriRef line pos

    else
        Err ("Expected IRI predicate at position " ++ String.fromInt pos)


parseObject : String -> Int -> Result String ( Term, Int )
parseObject line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if String.startsWith "_:" (String.dropLeft pos line) then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else if c == '"' then
        parseLiteral line pos

    else
        Err ("Expected IRI, blank node, or literal at position " ++ String.fromInt pos)


parseGraphLabel : String -> Int -> Result String ( Term, Int )
parseGraphLabel line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if String.startsWith "_:" (String.dropLeft pos line) then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected graph label at position " ++ String.fromInt pos)


parseIriRef : String -> Int -> Result String ( String, Int )
parseIriRef line pos =
    -- pos points to '<'
    parseIriRefHelper line (pos + 1) []


parseIriRefHelper : String -> Int -> List Char -> Result String ( String, Int )
parseIriRefHelper line pos acc =
    if pos >= String.length line then
        Err "Unterminated IRI"

    else
        let
            c : Char
            c =
                charAt line pos
        in
        if c == '>' then
            Ok ( String.fromList (List.reverse acc), pos + 1 )

        else if c == '\\' then
            parseUnicodeEscape line (pos + 1)
                |> Result.andThen
                    (\( ch, nextPos ) ->
                        parseIriRefHelper line nextPos (ch :: acc)
                    )

        else
            parseIriRefHelper line (pos + 1) (c :: acc)


parseBlankNodeLabel : String -> Int -> Result String ( String, Int )
parseBlankNodeLabel line startPos =
    let
        endPos : Int
        endPos =
            findEndOfBlankNodeLabel line startPos
    in
    if endPos == startPos then
        Err "Empty blank node label"

    else
        Ok ( String.slice startPos endPos line, endPos )


findEndOfBlankNodeLabel : String -> Int -> Int
findEndOfBlankNodeLabel line pos =
    if pos >= String.length line then
        pos

    else
        let
            c : Char
            c =
                charAt line pos
        in
        if isBlankNodeChar c then
            findEndOfBlankNodeLabel line (pos + 1)

        else
            pos


isBlankNodeChar : Char -> Bool
isBlankNodeChar c =
    Char.isAlphaNum c || c == '_' || c == '-' || c == '.'


parseLiteral : String -> Int -> Result String ( Term, Int )
parseLiteral line pos =
    -- pos points to opening '"'
    parseLiteralString line (pos + 1) []
        |> Result.andThen
            (\( value, pos2 ) ->
                if String.startsWith "^^" (String.dropLeft pos2 line) then
                    -- Typed literal
                    parseIriRef line (pos2 + 2)
                        |> Result.map
                            (\( datatype, pos3 ) ->
                                ( LiteralTerm { value = value, datatype = datatype, language = Nothing }, pos3 )
                            )

                else if charAt line pos2 == '@' then
                    -- Language-tagged literal
                    parseLangTag line (pos2 + 1)
                        |> Result.map
                            (\( lang, pos3 ) ->
                                ( LiteralTerm { value = value, datatype = rdfLangString, language = Just lang }, pos3 )
                            )

                else
                    -- Plain literal
                    Ok ( LiteralTerm { value = value, datatype = xsdString, language = Nothing }, pos2 )
            )


parseLiteralString : String -> Int -> List Char -> Result String ( String, Int )
parseLiteralString line pos acc =
    if pos >= String.length line then
        Err "Unterminated literal string"

    else
        let
            c : Char
            c =
                charAt line pos
        in
        if c == '"' then
            Ok ( String.fromList (List.reverse acc), pos + 1 )

        else if c == '\\' then
            parseStringEscape line (pos + 1)
                |> Result.andThen
                    (\( ch, nextPos ) ->
                        parseLiteralString line nextPos (ch :: acc)
                    )

        else
            parseLiteralString line (pos + 1) (c :: acc)


parseStringEscape : String -> Int -> Result String ( Char, Int )
parseStringEscape line pos =
    if pos >= String.length line then
        Err "Unterminated escape sequence"

    else
        let
            c : Char
            c =
                charAt line pos
        in
        case c of
            'n' ->
                Ok ( '\n', pos + 1 )

            'r' ->
                Ok ( '\u{000D}', pos + 1 )

            't' ->
                Ok ( '\t', pos + 1 )

            '\\' ->
                Ok ( '\\', pos + 1 )

            '"' ->
                Ok ( '"', pos + 1 )

            'b' ->
                Ok ( '\u{0008}', pos + 1 )

            'f' ->
                Ok ( '\u{000C}', pos + 1 )

            'u' ->
                parseHexChars line (pos + 1) 4
                    |> Result.map (\( code, p ) -> ( Char.fromCode code, p ))

            'U' ->
                parseHexChars line (pos + 1) 8
                    |> Result.map (\( code, p ) -> ( Char.fromCode code, p ))

            _ ->
                Err ("Unknown escape: \\" ++ String.fromChar c)


parseUnicodeEscape : String -> Int -> Result String ( Char, Int )
parseUnicodeEscape line pos =
    if pos >= String.length line then
        Err "Unterminated unicode escape"

    else
        let
            c : Char
            c =
                charAt line pos
        in
        case c of
            'u' ->
                parseHexChars line (pos + 1) 4
                    |> Result.map (\( code, p ) -> ( Char.fromCode code, p ))

            'U' ->
                parseHexChars line (pos + 1) 8
                    |> Result.map (\( code, p ) -> ( Char.fromCode code, p ))

            _ ->
                Err ("Expected 'u' or 'U' after '\\' in IRI, got: " ++ String.fromChar c)


parseHexChars : String -> Int -> Int -> Result String ( Int, Int )
parseHexChars line pos count =
    let
        hexStr : String
        hexStr =
            String.slice pos (pos + count) line
    in
    if String.length hexStr /= count then
        Err "Not enough hex digits"

    else
        case hexStringToInt hexStr of
            Just n ->
                Ok ( n, pos + count )

            Nothing ->
                Err ("Invalid hex: " ++ hexStr)


hexStringToInt : String -> Maybe Int
hexStringToInt str =
    str
        |> String.toLower
        |> String.toList
        |> List.foldl
            (\c acc ->
                acc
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


parseLangTag : String -> Int -> Result String ( String, Int )
parseLangTag line startPos =
    let
        endPos : Int
        endPos =
            findEndOfLangTag line startPos
    in
    if endPos == startPos then
        Err "Empty language tag"

    else
        Ok ( String.slice startPos endPos line, endPos )


findEndOfLangTag : String -> Int -> Int
findEndOfLangTag line pos =
    if pos >= String.length line then
        pos

    else
        let
            c : Char
            c =
                charAt line pos
        in
        if Char.isAlpha c || c == '-' || Char.isDigit c then
            findEndOfLangTag line (pos + 1)

        else
            pos


skipSpaces : String -> Int -> Int
skipSpaces line pos =
    if pos >= String.length line then
        pos

    else if charAt line pos == ' ' || charAt line pos == '\t' then
        skipSpaces line (pos + 1)

    else
        pos


charAt : String -> Int -> Char
charAt str pos =
    String.slice pos (pos + 1) str
        |> String.toList
        |> List.head
        |> Maybe.withDefault '\u{0000}'
