module JsonLd.Internal.Expansion.Expand exposing (expand)

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Value)
import Json.Encode as Encode
import JsonLd.Internal.Expansion.Context as Context exposing (ActiveContext, TermDefinition)
import JsonLd.Internal.JsonValue exposing (JsonType(..), classifyValue)


expand : ActiveContext -> Maybe String -> Value -> Result String Value
expand activeContext activeProperty element =
    case classifyValue element of
        NullValue ->
            Ok Encode.null

        StringValue s ->
            Ok (expandStringValue activeContext activeProperty s)

        NumberValue _ ->
            Ok (expandScalarValue activeContext activeProperty element)

        BoolValue _ ->
            Ok (expandScalarValue activeContext activeProperty element)

        ArrayValue items ->
            expandArray activeContext activeProperty items

        ObjectValue dict ->
            expandObject activeContext activeProperty dict




-- SCALAR EXPANSION


expandStringValue : ActiveContext -> Maybe String -> String -> Value
expandStringValue activeContext activeProperty str =
    case activeProperty of
        Nothing ->
            Encode.null

        Just prop ->
            case Context.getTermDefinition prop activeContext of
                Just termDef ->
                    if termDef.typeMapping == Just "@id" then
                        let
                            expandedId =
                                Context.expandIri activeContext str { vocab = False, documentRelative = True }
                        in
                        Encode.object [ ( "@id", Encode.string expandedId ) ]

                    else if termDef.typeMapping == Just "@vocab" then
                        let
                            expandedId =
                                Context.expandIri activeContext str { vocab = True, documentRelative = True }
                        in
                        Encode.object [ ( "@id", Encode.string expandedId ) ]

                    else
                        buildValueObject activeContext termDef str

                Nothing ->
                    Encode.object [ ( "@value", Encode.string str ) ]


buildValueObject : ActiveContext -> TermDefinition -> String -> Value
buildValueObject activeContext termDef str =
    let
        base =
            [ ( "@value", Encode.string str ) ]

        withType =
            case termDef.typeMapping of
                Just t ->
                    if t /= "@id" && t /= "@vocab" && t /= "@none" then
                        base ++ [ ( "@type", Encode.string t ) ]

                    else
                        base

                Nothing ->
                    base

        withLang =
            case termDef.languageMapping of
                Just (Just lang) ->
                    withType ++ [ ( "@language", Encode.string lang ) ]

                Just Nothing ->
                    withType

                Nothing ->
                    case activeContext.defaultLanguage of
                        Just lang ->
                            if termDef.typeMapping == Nothing then
                                withType ++ [ ( "@language", Encode.string lang ) ]

                            else
                                withType

                        Nothing ->
                            withType
    in
    Encode.object withLang


expandScalarValue : ActiveContext -> Maybe String -> Value -> Value
expandScalarValue activeContext activeProperty value =
    case activeProperty of
        Nothing ->
            Encode.null

        Just prop ->
            case Context.getTermDefinition prop activeContext of
                Just termDef ->
                    case termDef.typeMapping of
                        Just typeIri ->
                            if typeIri /= "@id" && typeIri /= "@vocab" && typeIri /= "@none" then
                                Encode.object
                                    [ ( "@value", value )
                                    , ( "@type", Encode.string typeIri )
                                    ]

                            else
                                Encode.object [ ( "@value", value ) ]

                        Nothing ->
                            Encode.object [ ( "@value", value ) ]

                Nothing ->
                    Encode.object [ ( "@value", value ) ]



-- ARRAY EXPANSION


expandArray : ActiveContext -> Maybe String -> List Value -> Result String Value
expandArray activeContext activeProperty items =
    items
        |> List.foldl
            (\item result ->
                result
                    |> Result.andThen
                        (\acc ->
                            expand activeContext activeProperty item
                                |> Result.map
                                    (\expanded ->
                                        case classifyValue expanded of
                                            ArrayValue innerItems ->
                                                acc ++ innerItems

                                            NullValue ->
                                                acc

                                            _ ->
                                                acc ++ [ expanded ]
                                    )
                        )
            )
            (Ok [])
        |> Result.map (\items_ -> Encode.list identity items_)



-- OBJECT EXPANSION


expandObject : ActiveContext -> Maybe String -> Dict String Value -> Result String Value
expandObject activeContext activeProperty dict =
    let
        ctxResult =
            case Dict.get "@context" dict of
                Just ctxVal ->
                    Context.processContext activeContext ctxVal

                Nothing ->
                    Ok activeContext
    in
    ctxResult
        |> Result.andThen
            (\newContext ->
                if isValueObject dict newContext then
                    expandValueObject newContext dict

                else
                    expandNodeObject newContext activeProperty dict
            )


isValueObject : Dict String Value -> ActiveContext -> Bool
isValueObject dict ctx =
    Dict.toList dict
        |> List.any
            (\( key, _ ) ->
                let
                    expandedKey =
                        Context.expandIri ctx key { vocab = True, documentRelative = False }
                in
                expandedKey == "@value"
            )


expandValueObject : ActiveContext -> Dict String Value -> Result String Value
expandValueObject activeContext dict =
    let
        expandedPairs =
            dict
                |> Dict.toList
                |> List.filterMap
                    (\( key, value ) ->
                        let
                            expandedKey =
                                Context.expandIri activeContext key { vocab = True, documentRelative = False }
                        in
                        if expandedKey == "@context" then
                            Nothing

                        else if expandedKey == "@type" then
                            case Decode.decodeValue Decode.string value of
                                Ok typeStr ->
                                    Just
                                        ( "@type"
                                        , Encode.string
                                            (Context.expandIri activeContext typeStr { vocab = True, documentRelative = False })
                                        )

                                Err _ ->
                                    Just ( "@type", value )

                        else
                            Just ( expandedKey, value )
                    )

        resultDict =
            Dict.fromList expandedPairs
    in
    case Dict.get "@value" resultDict of
        Just val ->
            case classifyValue val of
                NullValue ->
                    Ok Encode.null

                _ ->
                    Ok (Encode.object (Dict.toList resultDict))

        Nothing ->
            Ok Encode.null


expandNodeObject : ActiveContext -> Maybe String -> Dict String Value -> Result String Value
expandNodeObject activeContext activeProperty dict =
    let
        sortedKeys =
            Dict.keys dict |> List.sort
    in
    sortedKeys
        |> List.foldl
            (\key result ->
                result
                    |> Result.andThen
                        (\acc ->
                            let
                                value =
                                    Dict.get key dict |> Maybe.withDefault Encode.null

                                expandedKey =
                                    Context.expandIri activeContext key { vocab = True, documentRelative = False }
                            in
                            if expandedKey == "@context" then
                                Ok acc

                            else if expandedKey == "@id" then
                                case Decode.decodeValue Decode.string value of
                                    Ok idStr ->
                                        let
                                            expandedId =
                                                Context.expandIri activeContext idStr { vocab = False, documentRelative = True }
                                        in
                                        Ok (Dict.insert "@id" (Encode.string expandedId) acc)

                                    Err _ ->
                                        Ok acc

                            else if expandedKey == "@type" then
                                expandTypeValue activeContext value
                                    |> Result.map (\typeVal -> Dict.insert "@type" typeVal acc)

                            else if expandedKey == "@graph" then
                                expand activeContext (Just "@graph") value
                                    |> Result.map
                                        (\expanded ->
                                            let
                                                asArray =
                                                    ensureArray expanded
                                            in
                                            Dict.insert "@graph" asArray acc
                                        )

                            else if expandedKey == "@reverse" then
                                expandReverseProperty activeContext value
                                    |> Result.map
                                        (\reverseVal ->
                                            Dict.insert "@reverse" reverseVal acc
                                        )

                            else if expandedKey == "@list" then
                                expand activeContext activeProperty value
                                    |> Result.map
                                        (\expanded ->
                                            Dict.insert "@list" (ensureArray expanded) acc
                                        )

                            else if expandedKey == "@set" then
                                expand activeContext activeProperty value
                                    |> Result.map
                                        (\expanded ->
                                            mergeExpandedSet expanded acc
                                        )

                            else if String.startsWith "@" expandedKey then
                                Ok acc

                            else if expandedKey == "" then
                                Ok acc

                            else
                                expandProperty activeContext expandedKey key value
                                    |> Result.map
                                        (\expandedValues ->
                                            case expandedValues of
                                                [] ->
                                                    acc

                                                _ ->
                                                    let
                                                        existing =
                                                            Dict.get expandedKey acc
                                                                |> Maybe.map valueToList
                                                                |> Maybe.withDefault []

                                                        containerMapping =
                                                            Context.getTermDefinition key activeContext
                                                                |> Maybe.map .containerMapping
                                                                |> Maybe.withDefault []
                                                    in
                                                    if List.member "@list" containerMapping then
                                                        Dict.insert expandedKey
                                                            (Encode.object [ ( "@list", Encode.list identity expandedValues ) ])
                                                            acc

                                                    else
                                                        Dict.insert expandedKey
                                                            (Encode.list identity (existing ++ expandedValues))
                                                            acc
                                        )
                        )
            )
            (Ok Dict.empty)
        |> Result.map
            (\resultDict ->
                if Dict.isEmpty resultDict then
                    Encode.null

                else
                    Encode.object (Dict.toList resultDict)
            )


expandProperty : ActiveContext -> String -> String -> Value -> Result String (List Value)
expandProperty activeContext expandedKey originalKey value =
    expand activeContext (Just originalKey) value
        |> Result.map
            (\expanded ->
                case classifyValue expanded of
                    NullValue ->
                        []

                    ArrayValue items ->
                        items

                    _ ->
                        [ expanded ]
            )


expandTypeValue : ActiveContext -> Value -> Result String Value
expandTypeValue activeContext value =
    case Decode.decodeValue Decode.string value of
        Ok typeStr ->
            Ok
                (Encode.list Encode.string
                    [ Context.expandIri activeContext typeStr { vocab = True, documentRelative = False } ]
                )

        Err _ ->
            case Decode.decodeValue (Decode.list Decode.string) value of
                Ok typeList ->
                    Ok
                        (Encode.list Encode.string
                            (List.map
                                (\t ->
                                    Context.expandIri activeContext t { vocab = True, documentRelative = False }
                                )
                                typeList
                            )
                        )

                Err _ ->
                    Ok value


expandReverseProperty : ActiveContext -> Value -> Result String Value
expandReverseProperty activeContext value =
    case Decode.decodeValue (Decode.dict Decode.value) value of
        Ok reverseDict ->
            reverseDict
                |> Dict.toList
                |> List.foldl
                    (\( key, val ) result ->
                        result
                            |> Result.andThen
                                (\acc ->
                                    let
                                        expandedKey =
                                            Context.expandIri activeContext key { vocab = True, documentRelative = False }
                                    in
                                    expand activeContext (Just key) val
                                        |> Result.map
                                            (\expanded ->
                                                let
                                                    expandedItems =
                                                        case classifyValue expanded of
                                                            ArrayValue items ->
                                                                items

                                                            NullValue ->
                                                                []

                                                            _ ->
                                                                [ expanded ]

                                                    existing =
                                                        Dict.get expandedKey acc
                                                            |> Maybe.map valueToList
                                                            |> Maybe.withDefault []
                                                in
                                                Dict.insert expandedKey
                                                    (Encode.list identity (existing ++ expandedItems))
                                                    acc
                                            )
                                )
                    )
                    (Ok Dict.empty)
                |> Result.map (\d -> Encode.object (Dict.toList d))

        Err _ ->
            Err "@reverse value must be an object"


mergeExpandedSet : Value -> Dict String Value -> Dict String Value
mergeExpandedSet expanded acc =
    case classifyValue expanded of
        ArrayValue items ->
            List.foldl
                (\item a ->
                    case classifyValue item of
                        ObjectValue itemDict ->
                            Dict.foldl
                                (\k v d ->
                                    let
                                        existing =
                                            Dict.get k d
                                                |> Maybe.map valueToList
                                                |> Maybe.withDefault []

                                        new =
                                            valueToList v
                                    in
                                    Dict.insert k (Encode.list identity (existing ++ new)) d
                                )
                                a
                                itemDict

                        _ ->
                            a
                )
                acc
                items

        ObjectValue objDict ->
            Dict.foldl
                (\k v d ->
                    let
                        existing =
                            Dict.get k d
                                |> Maybe.map valueToList
                                |> Maybe.withDefault []

                        new =
                            valueToList v
                    in
                    Dict.insert k (Encode.list identity (existing ++ new)) d
                )
                acc
                objDict

        _ ->
            acc



-- HELPERS


ensureArray : Value -> Value
ensureArray value =
    case classifyValue value of
        ArrayValue _ ->
            value

        NullValue ->
            Encode.list identity []

        _ ->
            Encode.list identity [ value ]


valueToList : Value -> List Value
valueToList value =
    case Decode.decodeValue (Decode.list Decode.value) value of
        Ok list ->
            list

        Err _ ->
            [ value ]
