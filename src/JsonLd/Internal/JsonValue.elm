module JsonLd.Internal.JsonValue exposing (JsonValue(..), fromValue, toValue)

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Value)
import Json.Encode as Encode


type JsonValue
    = JNull
    | JString String
    | JNumber Float
    | JBool Bool
    | JArray (List JsonValue)
    | JObject (Dict String JsonValue)


fromValue : Value -> JsonValue
fromValue value =
    case Decode.decodeValue decoder value of
        Ok jv ->
            jv

        Err _ ->
            JNull


decoder : Decode.Decoder JsonValue
decoder =
    Decode.oneOf
        [ Decode.map (\pairs -> JObject (Dict.fromList pairs))
            (Decode.keyValuePairs (Decode.lazy (\_ -> decoder)))
        , Decode.map JString Decode.string
        , Decode.map JArray (Decode.list (Decode.lazy (\_ -> decoder)))
        , Decode.null JNull
        , Decode.map JBool Decode.bool
        , Decode.map JNumber Decode.float
        ]


toValue : JsonValue -> Value
toValue jv =
    case jv of
        JNull ->
            Encode.null

        JString s ->
            Encode.string s

        JNumber n ->
            Encode.float n

        JBool b ->
            Encode.bool b

        JArray items ->
            Encode.list toValue items

        JObject dict ->
            dict
                |> Dict.toList
                |> List.map (\( k, v ) -> ( k, toValue v ))
                |> Encode.object
