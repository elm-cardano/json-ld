module JsonValueTest exposing (suite)

import Dict
import Expect
import Json.Encode as Encode
import JsonLd.Internal.JsonValue exposing (JsonType(..), classifyValue)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "classifyValue"
        [ test "null" <|
            \_ ->
                classifyValue Encode.null
                    |> Expect.equal NullValue
        , test "string" <|
            \_ ->
                classifyValue (Encode.string "hello")
                    |> isStringValue "hello"
        , test "empty string" <|
            \_ ->
                classifyValue (Encode.string "")
                    |> isStringValue ""
        , test "true" <|
            \_ ->
                classifyValue (Encode.bool True)
                    |> Expect.equal (BoolValue True)
        , test "false" <|
            \_ ->
                classifyValue (Encode.bool False)
                    |> Expect.equal (BoolValue False)
        , test "integer" <|
            \_ ->
                classifyValue (Encode.int 42)
                    |> isNumberValue 42
        , test "float" <|
            \_ ->
                classifyValue (Encode.float 3.14)
                    |> isNumberValue 3.14
        , test "zero" <|
            \_ ->
                classifyValue (Encode.int 0)
                    |> isNumberValue 0
        , test "empty array" <|
            \_ ->
                classifyValue (Encode.list identity [])
                    |> isArrayOfLength 0
        , test "array with items" <|
            \_ ->
                classifyValue (Encode.list Encode.int [ 1, 2, 3 ])
                    |> isArrayOfLength 3
        , test "empty object" <|
            \_ ->
                classifyValue (Encode.object [])
                    |> isObjectWithKeys []
        , test "object with keys" <|
            \_ ->
                classifyValue
                    (Encode.object
                        [ ( "a", Encode.int 1 )
                        , ( "b", Encode.string "two" )
                        ]
                    )
                    |> isObjectWithKeys [ "a", "b" ]
        ]


isStringValue : String -> JsonType -> Expect.Expectation
isStringValue expected jsonType =
    case jsonType of
        StringValue s ->
            Expect.equal expected s

        other ->
            Expect.fail ("Expected StringValue \"" ++ expected ++ "\", got " ++ debugJsonType other)


isNumberValue : Float -> JsonType -> Expect.Expectation
isNumberValue expected jsonType =
    case jsonType of
        NumberValue n ->
            Expect.within (Expect.Absolute 0.0001) expected n

        other ->
            Expect.fail ("Expected NumberValue " ++ String.fromFloat expected ++ ", got " ++ debugJsonType other)


isArrayOfLength : Int -> JsonType -> Expect.Expectation
isArrayOfLength expected jsonType =
    case jsonType of
        ArrayValue items ->
            List.length items |> Expect.equal expected

        other ->
            Expect.fail ("Expected ArrayValue of length " ++ String.fromInt expected ++ ", got " ++ debugJsonType other)


isObjectWithKeys : List String -> JsonType -> Expect.Expectation
isObjectWithKeys expected jsonType =
    case jsonType of
        ObjectValue dict ->
            Dict.keys dict |> List.sort |> Expect.equal (List.sort expected)

        other ->
            Expect.fail ("Expected ObjectValue, got " ++ debugJsonType other)


debugJsonType : JsonType -> String
debugJsonType jsonType =
    case jsonType of
        NullValue ->
            "NullValue"

        StringValue s ->
            "StringValue \"" ++ s ++ "\""

        NumberValue n ->
            "NumberValue " ++ String.fromFloat n

        BoolValue b ->
            "BoolValue "
                ++ (if b then
                        "True"

                    else
                        "False"
                   )

        ArrayValue items ->
            "ArrayValue (length " ++ String.fromInt (List.length items) ++ ")"

        ObjectValue dict ->
            "ObjectValue (keys: " ++ String.join ", " (Dict.keys dict) ++ ")"
