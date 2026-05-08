module V4.NQuadsParse exposing (parse)

{-| elm/parser based NQuads parser.

Uses chompWhile for tight JS-level loops on regular characters,
and getChompedString for single-slice content extraction.
-}

import JsonLd.Rdf exposing (Dataset, Quad, Term(..), rdfLangString, xsdString)
import Parser exposing ((|.), (|=), Parser, Step(..))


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
            case Parser.run quadParser lineStr of
                Ok quad ->
                    parseLines (quad :: acc) rest

                Err deadEnds ->
                    Err ("Line " ++ String.fromInt lineNum ++ ": " ++ deadEndsToString deadEnds)


deadEndsToString : List Parser.DeadEnd -> String
deadEndsToString deadEnds =
    case deadEnds of
        [] ->
            "unknown error"

        first :: _ ->
            "parse error at col " ++ String.fromInt first.col ++ ": " ++ problemToString first.problem


problemToString : Parser.Problem -> String
problemToString problem =
    case problem of
        Parser.Expecting s ->
            "expecting " ++ s

        Parser.ExpectingSymbol s ->
            "expecting symbol " ++ s

        Parser.UnexpectedChar ->
            "unexpected character"

        Parser.Problem s ->
            s

        Parser.ExpectingEnd ->
            "expecting end of input"

        _ ->
            "parse error"



-- QUAD


quadParser : Parser Quad
quadParser =
    Parser.succeed (\s p o mg -> { subject = s, predicate = p, object = o, graph = mg })
        |= subject
        |. wsChars
        |= predicate
        |. wsChars
        |= object
        |. Parser.chompWhile isSpaceOrTab
        |= graphAndDot


subject : Parser Term
subject =
    Parser.oneOf
        [ Parser.map Iri iriRef
        , Parser.map BlankNode blankNodeLabel
        ]


predicate : Parser String
predicate =
    iriRef


object : Parser Term
object =
    Parser.oneOf
        [ Parser.map Iri iriRef
        , Parser.map BlankNode blankNodeLabel
        , literal
        ]


graphAndDot : Parser (Maybe Term)
graphAndDot =
    Parser.oneOf
        [ Parser.succeed Nothing
            |. Parser.token "."
        , Parser.succeed Just
            |= Parser.oneOf
                [ Parser.map Iri iriRef
                , Parser.map BlankNode blankNodeLabel
                ]
            |. Parser.chompWhile isSpaceOrTab
            |. Parser.token "."
        ]


wsChars : Parser ()
wsChars =
    Parser.chompIf isSpaceOrTab
        |. Parser.chompWhile isSpaceOrTab


isSpaceOrTab : Char -> Bool
isSpaceOrTab c =
    c == ' ' || c == '\t'



-- IRI REF


iriRef : Parser String
iriRef =
    Parser.succeed identity
        |. Parser.token "<"
        |= iriBody
        |. Parser.token ">"


iriBody : Parser String
iriBody =
    Parser.loop [] iriBodyStep
        |> Parser.map (List.reverse >> String.concat)


iriBodyStep : List String -> Parser (Step (List String) (List String))
iriBodyStep acc =
    Parser.oneOf
        [ Parser.succeed (\ch -> Loop (String.fromChar ch :: acc))
            |. Parser.token "\\"
            |= iriEscapeChar
        , Parser.succeed (\chunk -> Loop (chunk :: acc))
            |= (Parser.getChompedString <|
                    Parser.chompIf (\c -> c /= '>' && c /= '\\')
                        |. Parser.chompWhile (\c -> c /= '>' && c /= '\\')
               )
        , Parser.succeed (Done acc)
        ]


iriEscapeChar : Parser Char
iriEscapeChar =
    Parser.oneOf
        [ Parser.succeed identity |. Parser.token "u" |= hex4
        , Parser.succeed identity |. Parser.token "U" |= hex8
        ]



-- BLANK NODE


blankNodeLabel : Parser String
blankNodeLabel =
    Parser.succeed identity
        |. Parser.token "_:"
        |= Parser.getChompedString
            (Parser.chompIf isBlankNodeChar
                |. Parser.chompWhile isBlankNodeChar
            )


isBlankNodeChar : Char -> Bool
isBlankNodeChar c =
    Char.isAlphaNum c || c == '_' || c == '-' || c == '.'



-- LITERAL


literal : Parser Term
literal =
    Parser.succeed identity
        |. Parser.token "\""
        |= literalBody
        |> Parser.andThen
            (\value ->
                Parser.oneOf
                    [ Parser.succeed (\dt -> LiteralTerm { value = value, datatype = dt, language = Nothing })
                        |. Parser.token "^^"
                        |= iriRef
                    , Parser.succeed (\lang -> LiteralTerm { value = value, datatype = rdfLangString, language = Just lang })
                        |. Parser.token "@"
                        |= langTag
                    , Parser.succeed (LiteralTerm { value = value, datatype = xsdString, language = Nothing })
                    ]
            )


literalBody : Parser String
literalBody =
    Parser.loop [] literalBodyStep
        |> Parser.map (List.reverse >> String.concat)


literalBodyStep : List String -> Parser (Step (List String) (List String))
literalBodyStep acc =
    Parser.oneOf
        [ Parser.succeed (Done acc)
            |. Parser.token "\""
        , Parser.succeed (\ch -> Loop (String.fromChar ch :: acc))
            |. Parser.token "\\"
            |= stringEscapeChar
        , Parser.succeed (\chunk -> Loop (chunk :: acc))
            |= (Parser.getChompedString <|
                    Parser.chompIf (\c -> c /= '"' && c /= '\\')
                        |. Parser.chompWhile (\c -> c /= '"' && c /= '\\')
               )
        ]


stringEscapeChar : Parser Char
stringEscapeChar =
    Parser.oneOf
        [ Parser.succeed '\n' |. Parser.token "n"
        , Parser.succeed '\u{000D}' |. Parser.token "r"
        , Parser.succeed '\t' |. Parser.token "t"
        , Parser.succeed '\\' |. Parser.token "\\"
        , Parser.succeed '"' |. Parser.token "\""
        , Parser.succeed '\u{0008}' |. Parser.token "b"
        , Parser.succeed '\u{000C}' |. Parser.token "f"
        , Parser.succeed identity |. Parser.token "u" |= hex4
        , Parser.succeed identity |. Parser.token "U" |= hex8
        ]



-- LANGUAGE TAG


langTag : Parser String
langTag =
    Parser.getChompedString
        (Parser.chompIf (\c -> Char.isAlpha c)
            |. Parser.chompWhile (\c -> Char.isAlpha c || c == '-' || Char.isDigit c)
        )



-- HEX


hex4 : Parser Char
hex4 =
    Parser.getChompedString
        (Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
        )
        |> Parser.andThen hexToChar


hex8 : Parser Char
hex8 =
    Parser.getChompedString
        (Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
            |. Parser.chompIf isHexDigit
        )
        |> Parser.andThen hexToChar


hexToChar : String -> Parser Char
hexToChar hexStr =
    case hexStringToInt hexStr of
        Just code ->
            Parser.succeed (Char.fromCode code)

        Nothing ->
            Parser.problem ("Invalid hex: " ++ hexStr)


isHexDigit : Char -> Bool
isHexDigit c =
    Char.isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')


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
