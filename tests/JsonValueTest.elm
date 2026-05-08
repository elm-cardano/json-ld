module JsonValueTest exposing (suite)

import Dict
import Expect
import Json.Encode as Encode
import JsonLd.Internal.JsonValue exposing (JsonValue(..), fromValue, toValue)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "JsonValue"
        [ fromValueTests
        , roundTripTests
        ]


fromValueTests : Test
fromValueTests =
    describe "fromValue"
        [ test "null" <|
            \_ ->
                fromValue Encode.null
                    |> Expect.equal JNull
        , test "string" <|
            \_ ->
                fromValue (Encode.string "hello")
                    |> Expect.equal (JString "hello")
        , test "empty string" <|
            \_ ->
                fromValue (Encode.string "")
                    |> Expect.equal (JString "")
        , test "true" <|
            \_ ->
                fromValue (Encode.bool True)
                    |> Expect.equal (JBool True)
        , test "false" <|
            \_ ->
                fromValue (Encode.bool False)
                    |> Expect.equal (JBool False)
        , test "integer" <|
            \_ ->
                fromValue (Encode.int 42)
                    |> isNumber 42
        , test "float" <|
            \_ ->
                fromValue (Encode.float 3.14)
                    |> isNumber 3.14
        , test "zero" <|
            \_ ->
                fromValue (Encode.int 0)
                    |> isNumber 0
        , test "empty array" <|
            \_ ->
                fromValue (Encode.list identity [])
                    |> Expect.equal (JArray [])
        , test "array with items" <|
            \_ ->
                fromValue (Encode.list Encode.int [ 1, 2, 3 ])
                    |> isArrayOfLength 3
        , test "empty object" <|
            \_ ->
                fromValue (Encode.object [])
                    |> Expect.equal (JObject Dict.empty)
        , test "object with keys" <|
            \_ ->
                fromValue
                    (Encode.object
                        [ ( "a", Encode.int 1 )
                        , ( "b", Encode.string "two" )
                        ]
                    )
                    |> isObjectWithKeys [ "a", "b" ]
        , test "nested object" <|
            \_ ->
                fromValue
                    (Encode.object
                        [ ( "inner", Encode.object [ ( "x", Encode.int 1 ) ] ) ]
                    )
                    |> isObjectWithKeys [ "inner" ]
        , test "nested array values are JsonValue, not Value" <|
            \_ ->
                fromValue (Encode.list Encode.string [ "a", "b" ])
                    |> Expect.equal (JArray [ JString "a", JString "b" ])
        ]


roundTripTests : Test
roundTripTests =
    describe "fromValue >> toValue round-trip"
        [ test "null round-trips" <|
            \_ ->
                Encode.null
                    |> fromValue
                    |> toValue
                    |> Encode.encode 0
                    |> Expect.equal "null"
        , test "string round-trips" <|
            \_ ->
                Encode.string "hello"
                    |> fromValue
                    |> toValue
                    |> Encode.encode 0
                    |> Expect.equal "\"hello\""
        , test "object round-trips" <|
            \_ ->
                let
                    original : String
                    original =
                        Encode.object [ ( "a", Encode.int 1 ), ( "b", Encode.string "two" ) ]
                            |> Encode.encode 0
                in
                Encode.object [ ( "a", Encode.int 1 ), ( "b", Encode.string "two" ) ]
                    |> fromValue
                    |> toValue
                    |> Encode.encode 0
                    |> Expect.equal original
        ]



-- HELPERS


isNumber : Float -> JsonValue -> Expect.Expectation
isNumber expected jv =
    case jv of
        JNumber n ->
            Expect.within (Expect.Absolute 0.0001) expected n

        _ ->
            Expect.fail ("Expected JNumber " ++ String.fromFloat expected ++ ", got " ++ debugJsonValue jv)


isArrayOfLength : Int -> JsonValue -> Expect.Expectation
isArrayOfLength expected jv =
    case jv of
        JArray items ->
            List.length items |> Expect.equal expected

        _ ->
            Expect.fail ("Expected JArray of length " ++ String.fromInt expected ++ ", got " ++ debugJsonValue jv)


isObjectWithKeys : List String -> JsonValue -> Expect.Expectation
isObjectWithKeys expected jv =
    case jv of
        JObject dict ->
            Dict.keys dict |> List.sort |> Expect.equal (List.sort expected)

        _ ->
            Expect.fail ("Expected JObject, got " ++ debugJsonValue jv)


debugJsonValue : JsonValue -> String
debugJsonValue jv =
    case jv of
        JNull ->
            "JNull"

        JString s ->
            "JString \"" ++ s ++ "\""

        JNumber n ->
            "JNumber " ++ String.fromFloat n

        JBool b ->
            "JBool "
                ++ (if b then
                        "True"

                    else
                        "False"
                   )

        JArray items ->
            "JArray (length " ++ String.fromInt (List.length items) ++ ")"

        JObject dict ->
            "JObject (keys: " ++ String.join ", " (Dict.keys dict) ++ ")"
