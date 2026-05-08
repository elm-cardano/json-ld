module V2.NQuadsParse exposing (parse)

import Array exposing (Array)
import JsonLd.Rdf exposing (Dataset, Quad, Term(..), rdfLangString, xsdString)


type alias Line =
    { chars : Array Char
    , raw : String
    , len : Int
    }


newLine : String -> Line
newLine str =
    let
        chars : Array Char
        chars =
            Array.fromList (String.toList str)
    in
    { chars = chars
    , raw = str
    , len = Array.length chars
    }


charAt : Line -> Int -> Char
charAt line pos =
    Array.get pos line.chars |> Maybe.withDefault '\u{0000}'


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
                                        let
                                            pos4 : Int
                                            pos4 =
                                                skipSpaces line pos3
                                        in
                                        parseGraphAndDot line pos4 subject predicate object
                                    )
                        )
            )


parseGraphAndDot : Line -> Int -> Term -> String -> Term -> Result String Quad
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


parseSubject : Line -> Int -> Result String ( Term, Int )
parseSubject line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if c == '_' && charAt line (pos + 1) == ':' then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected IRI or blank node at position " ++ String.fromInt pos)


parsePredicate : Line -> Int -> Result String ( String, Int )
parsePredicate line pos =
    if charAt line pos == '<' then
        parseIriRef line pos

    else
        Err ("Expected IRI predicate at position " ++ String.fromInt pos)


parseObject : Line -> Int -> Result String ( Term, Int )
parseObject line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if c == '_' && charAt line (pos + 1) == ':' then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else if c == '"' then
        parseLiteral line pos

    else
        Err ("Expected IRI, blank node, or literal at position " ++ String.fromInt pos)


parseGraphLabel : Line -> Int -> Result String ( Term, Int )
parseGraphLabel line pos =
    let
        c : Char
        c =
            charAt line pos
    in
    if c == '<' then
        parseIriRef line pos |> Result.map (\( iri, p ) -> ( Iri iri, p ))

    else if c == '_' && charAt line (pos + 1) == ':' then
        parseBlankNodeLabel line (pos + 2) |> Result.map (\( label, p ) -> ( BlankNode label, p ))

    else
        Err ("Expected graph label at position " ++ String.fromInt pos)


parseIriRef : Line -> Int -> Result String ( String, Int )
parseIriRef line pos =
    parseIriRefHelper line (pos + 1) []


parseIriRefHelper : Line -> Int -> List Char -> Result String ( String, Int )
parseIriRefHelper line pos acc =
    if pos >= line.len then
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


parseLiteral : Line -> Int -> Result String ( Term, Int )
parseLiteral line pos =
    parseLiteralString line (pos + 1) []
        |> Result.andThen
            (\( value, pos2 ) ->
                if charAt line pos2 == '^' && charAt line (pos2 + 1) == '^' then
                    parseIriRef line (pos2 + 2)
                        |> Result.map
                            (\( datatype, pos3 ) ->
                                ( LiteralTerm { value = value, datatype = datatype, language = Nothing }, pos3 )
                            )

                else if charAt line pos2 == '@' then
                    parseLangTag line (pos2 + 1)
                        |> Result.map
                            (\( lang, pos3 ) ->
                                ( LiteralTerm { value = value, datatype = rdfLangString, language = Just lang }, pos3 )
                            )

                else
                    Ok ( LiteralTerm { value = value, datatype = xsdString, language = Nothing }, pos2 )
            )


parseLiteralString : Line -> Int -> List Char -> Result String ( String, Int )
parseLiteralString line pos acc =
    if pos >= line.len then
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


parseStringEscape : Line -> Int -> Result String ( Char, Int )
parseStringEscape line pos =
    if pos >= line.len then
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


parseUnicodeEscape : Line -> Int -> Result String ( Char, Int )
parseUnicodeEscape line pos =
    if pos >= line.len then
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


parseHexChars : Line -> Int -> Int -> Result String ( Int, Int )
parseHexChars line pos count =
    let
        hexStr : String
        hexStr =
            String.slice pos (pos + count) line.raw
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


skipSpaces : Line -> Int -> Int
skipSpaces line pos =
    if pos >= line.len then
        pos

    else
        let
            c : Char
            c =
                charAt line pos
        in
        if c == ' ' || c == '\t' then
            skipSpaces line (pos + 1)

        else
            pos
