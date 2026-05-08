module JsonLd.Internal.JsonValue exposing (JsonType(..), classifyValue)

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Value)


type JsonType
    = NullValue
    | StringValue String
    | NumberValue Float
    | BoolValue Bool
    | ArrayValue (List Value)
    | ObjectValue (Dict String Value)


classifyValue : Value -> JsonType
classifyValue value =
    case Decode.decodeValue (Decode.null ()) value of
        Ok () ->
            NullValue

        Err _ ->
            case Decode.decodeValue Decode.string value of
                Ok s ->
                    StringValue s

                Err _ ->
                    case Decode.decodeValue Decode.bool value of
                        Ok b ->
                            BoolValue b

                        Err _ ->
                            case Decode.decodeValue Decode.float value of
                                Ok n ->
                                    NumberValue n

                                Err _ ->
                                    case Decode.decodeValue (Decode.list Decode.value) value of
                                        Ok list ->
                                            ArrayValue list

                                        Err _ ->
                                            case Decode.decodeValue (Decode.keyValuePairs Decode.value) value of
                                                Ok pairs ->
                                                    ObjectValue (Dict.fromList pairs)

                                                Err _ ->
                                                    NullValue
