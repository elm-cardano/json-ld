module V2.ClassifyValue exposing (classifyValue)

import Dict
import Json.Decode as Decode exposing (Value)
import JsonLd.Internal.JsonValue exposing (JsonType(..))


classifyDecoder : Decode.Decoder JsonType
classifyDecoder =
    Decode.oneOf
        [ Decode.map (\pairs -> ObjectValue (Dict.fromList pairs)) (Decode.keyValuePairs Decode.value)
        , Decode.map StringValue Decode.string
        , Decode.map ArrayValue (Decode.list Decode.value)
        , Decode.null NullValue
        , Decode.map BoolValue Decode.bool
        , Decode.map NumberValue Decode.float
        ]


classifyValue : Value -> JsonType
classifyValue value =
    case Decode.decodeValue classifyDecoder value of
        Ok jt ->
            jt

        Err _ ->
            NullValue
