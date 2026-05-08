module JsonLd.Internal.NQuads.Serialize exposing (serialize, serializeQuad)

import JsonLd.Rdf exposing (Dataset, Literal, Quad, Term(..), xsdString)


serialize : Dataset -> String
serialize dataset =
    dataset
        |> List.map serializeQuad
        |> String.concat


serializeQuad : Quad -> String
serializeQuad quad =
    let
        s : String
        s =
            serializeTerm quad.subject

        p : String
        p =
            "<" ++ quad.predicate ++ ">"

        o : String
        o =
            serializeTerm quad.object

        g : String
        g =
            case quad.graph of
                Nothing ->
                    ""

                Just graphTerm ->
                    " " ++ serializeTerm graphTerm
    in
    s ++ " " ++ p ++ " " ++ o ++ g ++ " .\n"


serializeTerm : Term -> String
serializeTerm term =
    case term of
        Iri iri ->
            "<" ++ iri ++ ">"

        BlankNode label ->
            "_:" ++ label

        LiteralTerm lit ->
            serializeLiteral lit


serializeLiteral : Literal -> String
serializeLiteral lit =
    let
        escaped : String
        escaped =
            "\"" ++ escapeString lit.value ++ "\""
    in
    case lit.language of
        Just lang ->
            escaped ++ "@" ++ lang

        Nothing ->
            if lit.datatype == xsdString then
                escaped

            else
                escaped ++ "^^<" ++ lit.datatype ++ ">"


escapeString : String -> String
escapeString input =
    input
        |> String.toList
        |> List.map escapeChar
        |> String.concat


escapeChar : Char -> String
escapeChar c =
    case c of
        '\\' ->
            "\\\\"

        '"' ->
            "\\\""

        '\n' ->
            "\\n"

        '\u{000D}' ->
            "\\r"

        '\t' ->
            "\\t"

        '\u{0008}' ->
            "\\b"

        '\u{000C}' ->
            "\\f"

        _ ->
            let
                code : Int
                code =
                    Char.toCode c
            in
            if code <= 0x1F || code == 0x7F then
                "\\u" ++ hexPad 4 code

            else if code >= 0x00010000 then
                "\\U" ++ hexPad 8 code

            else
                String.fromChar c


hexPad : Int -> Int -> String
hexPad width n =
    let
        hex : String
        hex =
            toHexString n
    in
    String.padLeft width '0' hex


toHexString : Int -> String
toHexString n =
    if n < 16 then
        String.fromChar (hexDigit n)

    else
        toHexString (n // 16) ++ String.fromChar (hexDigit (modBy 16 n))


hexDigit : Int -> Char
hexDigit n =
    if n < 10 then
        Char.fromCode (n + 0x30)

    else
        Char.fromCode (n - 10 + 0x41)
