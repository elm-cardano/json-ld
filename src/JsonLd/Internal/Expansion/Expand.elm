module JsonLd.Internal.Expansion.Expand exposing (expand)

import Dict exposing (Dict)
import JsonLd.Internal.Expansion.Context as Context exposing (ActiveContext, TermDefinition)
import JsonLd.Internal.JsonValue exposing (JsonValue(..), toValue)


expand : ActiveContext -> Maybe String -> JsonValue -> Result String JsonValue
expand activeContext activeProperty element =
    case element of
        JNull ->
            Ok JNull

        JString s ->
            Ok (expandStringValue activeContext activeProperty s)

        JNumber _ ->
            Ok (expandScalarValue activeContext activeProperty element)

        JBool _ ->
            Ok (expandScalarValue activeContext activeProperty element)

        JArray items ->
            expandArray activeContext activeProperty items

        JObject dict ->
            expandObject activeContext activeProperty dict



-- SCALAR EXPANSION


expandStringValue : ActiveContext -> Maybe String -> String -> JsonValue
expandStringValue activeContext activeProperty str =
    case activeProperty of
        Nothing ->
            JNull

        Just prop ->
            case Context.getTermDefinition prop activeContext of
                Just termDef ->
                    if termDef.typeMapping == Just "@id" then
                        let
                            expandedId : String
                            expandedId =
                                Context.expandIri activeContext str { vocab = False, documentRelative = True }
                        in
                        JObject (Dict.singleton "@id" (JString expandedId))

                    else if termDef.typeMapping == Just "@vocab" then
                        let
                            expandedId : String
                            expandedId =
                                Context.expandIri activeContext str { vocab = True, documentRelative = True }
                        in
                        JObject (Dict.singleton "@id" (JString expandedId))

                    else
                        buildValueObject activeContext termDef str

                Nothing ->
                    JObject (Dict.singleton "@value" (JString str))


buildValueObject : ActiveContext -> TermDefinition -> String -> JsonValue
buildValueObject activeContext termDef str =
    let
        base : List ( String, JsonValue )
        base =
            [ ( "@value", JString str ) ]

        withType : List ( String, JsonValue )
        withType =
            case termDef.typeMapping of
                Just t ->
                    if t /= "@id" && t /= "@vocab" && t /= "@none" then
                        base ++ [ ( "@type", JString t ) ]

                    else
                        base

                Nothing ->
                    base

        withLang : List ( String, JsonValue )
        withLang =
            case termDef.languageMapping of
                Just (Just lang) ->
                    withType ++ [ ( "@language", JString lang ) ]

                Just Nothing ->
                    withType

                Nothing ->
                    case activeContext.defaultLanguage of
                        Just lang ->
                            if termDef.typeMapping == Nothing then
                                withType ++ [ ( "@language", JString lang ) ]

                            else
                                withType

                        Nothing ->
                            withType
    in
    JObject (Dict.fromList withLang)


expandScalarValue : ActiveContext -> Maybe String -> JsonValue -> JsonValue
expandScalarValue activeContext activeProperty value =
    case activeProperty of
        Nothing ->
            JNull

        Just prop ->
            case Context.getTermDefinition prop activeContext of
                Just termDef ->
                    case termDef.typeMapping of
                        Just typeIri ->
                            if typeIri /= "@id" && typeIri /= "@vocab" && typeIri /= "@none" then
                                JObject
                                    (Dict.fromList
                                        [ ( "@value", value )
                                        , ( "@type", JString typeIri )
                                        ]
                                    )

                            else
                                JObject (Dict.singleton "@value" value)

                        Nothing ->
                            JObject (Dict.singleton "@value" value)

                Nothing ->
                    JObject (Dict.singleton "@value" value)



-- ARRAY EXPANSION


expandArray : ActiveContext -> Maybe String -> List JsonValue -> Result String JsonValue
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
                                        case expanded of
                                            JArray innerItems ->
                                                innerItems :: acc

                                            JNull ->
                                                acc

                                            _ ->
                                                [ expanded ] :: acc
                                    )
                        )
            )
            (Ok [])
        |> Result.map (JArray << List.concat << List.reverse)



-- OBJECT EXPANSION


expandObject : ActiveContext -> Maybe String -> Dict String JsonValue -> Result String JsonValue
expandObject activeContext activeProperty dict =
    let
        ctxResult : Result String ActiveContext
        ctxResult =
            case Dict.get "@context" dict of
                Just ctxVal ->
                    Context.processContext activeContext (toValue ctxVal)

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


isValueObject : Dict String JsonValue -> ActiveContext -> Bool
isValueObject dict ctx =
    Dict.toList dict
        |> List.any
            (\( key, _ ) ->
                let
                    expandedKey : String
                    expandedKey =
                        Context.expandIri ctx key { vocab = True, documentRelative = False }
                in
                expandedKey == "@value"
            )


expandValueObject : ActiveContext -> Dict String JsonValue -> Result String JsonValue
expandValueObject activeContext dict =
    let
        expandedPairs : List ( String, JsonValue )
        expandedPairs =
            dict
                |> Dict.toList
                |> List.filterMap
                    (\( key, value ) ->
                        let
                            expandedKey : String
                            expandedKey =
                                Context.expandIri activeContext key { vocab = True, documentRelative = False }
                        in
                        if expandedKey == "@context" then
                            Nothing

                        else if expandedKey == "@type" then
                            case value of
                                JString typeStr ->
                                    Just
                                        ( "@type"
                                        , JString
                                            (Context.expandIri activeContext typeStr { vocab = True, documentRelative = False })
                                        )

                                _ ->
                                    Just ( "@type", value )

                        else
                            Just ( expandedKey, value )
                    )

        resultDict : Dict String JsonValue
        resultDict =
            Dict.fromList expandedPairs
    in
    case Dict.get "@value" resultDict of
        Just JNull ->
            Ok JNull

        Just _ ->
            Ok (JObject resultDict)

        Nothing ->
            Ok JNull


expandNodeObject : ActiveContext -> Maybe String -> Dict String JsonValue -> Result String JsonValue
expandNodeObject activeContext activeProperty dict =
    let
        sortedKeys : List String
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
                                expandedKey : String
                                expandedKey =
                                    Context.expandIri activeContext key { vocab = True, documentRelative = False }
                            in
                            if expandedKey == "@context" then
                                Ok acc

                            else
                                let
                                    value : JsonValue
                                    value =
                                        Dict.get key dict |> Maybe.withDefault JNull
                                in
                                if expandedKey == "@id" then
                                    case value of
                                        JString idStr ->
                                            let
                                                expandedId : String
                                                expandedId =
                                                    Context.expandIri activeContext idStr { vocab = False, documentRelative = True }
                                            in
                                            Ok (Dict.insert "@id" (JString expandedId) acc)

                                        _ ->
                                            Ok acc

                                else if expandedKey == "@type" then
                                    expandTypeValue activeContext value
                                        |> Result.map (\typeVal -> Dict.insert "@type" typeVal acc)

                                else if expandedKey == "@graph" then
                                    expand activeContext (Just "@graph") value
                                        |> Result.map
                                            (\expanded ->
                                                Dict.insert "@graph" (ensureArray expanded) acc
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
                                                Dict.insert "@set" (ensureArray expanded) acc
                                            )

                                else if String.startsWith "@" expandedKey then
                                    Ok acc

                                else if expandedKey == "" then
                                    Ok acc

                                else
                                    expandProperty activeContext key value
                                        |> Result.map
                                            (\expandedValues ->
                                                case expandedValues of
                                                    [] ->
                                                        acc

                                                    _ ->
                                                        let
                                                            containerMapping : List String
                                                            containerMapping =
                                                                Context.getTermDefinition key activeContext
                                                                    |> Maybe.map .containerMapping
                                                                    |> Maybe.withDefault []
                                                        in
                                                        if List.member "@list" containerMapping then
                                                            Dict.insert expandedKey
                                                                (JObject (Dict.singleton "@list" (JArray expandedValues)))
                                                                acc

                                                        else
                                                            let
                                                                existing : List JsonValue
                                                                existing =
                                                                    Dict.get expandedKey acc
                                                                        |> Maybe.map valueToList
                                                                        |> Maybe.withDefault []
                                                            in
                                                            Dict.insert expandedKey
                                                                (JArray (existing ++ expandedValues))
                                                                acc
                                            )
                        )
            )
            (Ok Dict.empty)
        |> Result.map
            (\resultDict ->
                if Dict.isEmpty resultDict then
                    JNull

                else
                    case Dict.get "@set" resultDict of
                        Just setValue ->
                            setValue

                        Nothing ->
                            JObject resultDict
            )


expandProperty : ActiveContext -> String -> JsonValue -> Result String (List JsonValue)
expandProperty activeContext originalKey value =
    let
        propertyContext : ActiveContext
        propertyContext =
            case Context.getTermDefinition originalKey activeContext of
                Just termDef ->
                    case termDef.scopedContext of
                        Just ctxVal ->
                            case Context.processContext activeContext ctxVal of
                                Ok ctx ->
                                    ctx

                                Err _ ->
                                    activeContext

                        Nothing ->
                            activeContext

                Nothing ->
                    activeContext
    in
    expand propertyContext (Just originalKey) value
        |> Result.map
            (\expanded ->
                case expanded of
                    JNull ->
                        []

                    JArray items ->
                        items

                    _ ->
                        [ expanded ]
            )


expandTypeValue : ActiveContext -> JsonValue -> Result String JsonValue
expandTypeValue activeContext value =
    case value of
        JString typeStr ->
            Ok
                (JArray
                    [ JString (Context.expandIri activeContext typeStr { vocab = True, documentRelative = False }) ]
                )

        JArray items ->
            let
                expanded : List JsonValue
                expanded =
                    List.filterMap
                        (\item ->
                            case item of
                                JString t ->
                                    Just (JString (Context.expandIri activeContext t { vocab = True, documentRelative = False }))

                                _ ->
                                    Nothing
                        )
                        items
            in
            Ok (JArray expanded)

        _ ->
            Ok value


expandReverseProperty : ActiveContext -> JsonValue -> Result String JsonValue
expandReverseProperty activeContext value =
    case value of
        JObject reverseDict ->
            reverseDict
                |> Dict.foldl
                    (\key val result ->
                        result
                            |> Result.andThen
                                (\acc ->
                                    expand activeContext (Just key) val
                                        |> Result.map
                                            (\expanded ->
                                                let
                                                    expandedKey : String
                                                    expandedKey =
                                                        Context.expandIri activeContext key { vocab = True, documentRelative = False }

                                                    expandedItems : List JsonValue
                                                    expandedItems =
                                                        case expanded of
                                                            JArray items ->
                                                                items

                                                            JNull ->
                                                                []

                                                            _ ->
                                                                [ expanded ]

                                                    existing : List JsonValue
                                                    existing =
                                                        Dict.get expandedKey acc
                                                            |> Maybe.map valueToList
                                                            |> Maybe.withDefault []
                                                in
                                                Dict.insert expandedKey
                                                    (JArray (existing ++ expandedItems))
                                                    acc
                                            )
                                )
                    )
                    (Ok Dict.empty)
                |> Result.map (\d -> JObject d)

        _ ->
            Err "@reverse value must be an object"



-- HELPERS


ensureArray : JsonValue -> JsonValue
ensureArray value =
    case value of
        JArray _ ->
            value

        JNull ->
            JArray []

        _ ->
            JArray [ value ]


valueToList : JsonValue -> List JsonValue
valueToList value =
    case value of
        JArray list ->
            list

        _ ->
            [ value ]
