module JsonLd.Internal.Expansion.ToRdf exposing (toRdf)

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Value)
import JsonLd.Rdf exposing (..)


type alias BlankNodeState =
    { counter : Int }


toRdf : Value -> Dataset
toRdf expandedDoc =
    let
        ( quads, _ ) =
            case classifyValue expandedDoc of
                ArrayValue items ->
                    List.foldl
                        (\item ( acc, state ) ->
                            let
                                ( newQuads, newState ) =
                                    processNode item Nothing state
                            in
                            ( acc ++ newQuads, newState )
                        )
                        ( [], { counter = 0 } )
                        items

                ObjectValue _ ->
                    processNode expandedDoc Nothing { counter = 0 }

                _ ->
                    ( [], { counter = 0 } )
    in
    quads


processNode : Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processNode node graphName state =
    case classifyValue node of
        ObjectValue dict ->
            processNodeObject dict graphName state

        _ ->
            ( [], state )


processNodeObject : Dict String Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processNodeObject dict graphName state =
    let
        ( subject, state1 ) =
            case Dict.get "@id" dict of
                Just idVal ->
                    case Decode.decodeValue Decode.string idVal of
                        Ok idStr ->
                            if String.startsWith "_:" idStr then
                                ( BlankNode (String.dropLeft 2 idStr), state )

                            else
                                ( Iri idStr, state )

                        Err _ ->
                            generateBlankNode state

                Nothing ->
                    generateBlankNode state
    in
    case Dict.get "@graph" dict of
        Just graphVal ->
            let
                ( graphQuads, state2 ) =
                    processGraphValue graphVal subject state1

                ( propertyQuads, state3 ) =
                    processProperties subject dict graphName state2
            in
            ( graphQuads ++ propertyQuads, state3 )

        Nothing ->
            processProperties subject dict graphName state1


processGraphValue : Value -> Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processGraphValue graphVal graphLabel state =
    case classifyValue graphVal of
        ArrayValue items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( quads, newSt ) =
                            processNode item (Just graphLabel) st
                    in
                    ( acc ++ quads, newSt )
                )
                ( [], state )
                items

        _ ->
            processNode graphVal (Just graphLabel) state


processProperties : Term -> Dict String Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processProperties subject dict graphName state =
    Dict.toList dict
        |> List.foldl
            (\( property, values ) ( acc, st ) ->
                if property == "@id" || property == "@context" || property == "@graph" then
                    ( acc, st )

                else if property == "@type" then
                    let
                        typeQuads =
                            processTypeProperty subject values graphName
                    in
                    ( acc ++ typeQuads, st )

                else if property == "@reverse" then
                    let
                        ( reverseQuads, newSt ) =
                            processReverseProperty subject values graphName st
                    in
                    ( acc ++ reverseQuads, newSt )

                else if String.startsWith "@" property then
                    ( acc, st )

                else
                    let
                        ( quads, newSt ) =
                            processPropertyValues subject property values graphName st
                    in
                    ( acc ++ quads, newSt )
            )
            ( [], state )


processTypeProperty : Term -> Value -> Maybe Term -> List Quad
processTypeProperty subject typeVal graphName =
    let
        types =
            case classifyValue typeVal of
                ArrayValue items ->
                    List.filterMap
                        (\item ->
                            case Decode.decodeValue Decode.string item of
                                Ok s ->
                                    Just s

                                Err _ ->
                                    Nothing
                        )
                        items

                StringValue s ->
                    [ s ]

                _ ->
                    []
    in
    List.map
        (\typeIri ->
            { subject = subject
            , predicate = rdfType
            , object = Iri typeIri
            , graph = graphName
            }
        )
        types


processReverseProperty : Term -> Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processReverseProperty subject reverseVal graphName state =
    case classifyValue reverseVal of
        ObjectValue reverseDict ->
            Dict.toList reverseDict
                |> List.foldl
                    (\( property, values ) ( acc, st ) ->
                        let
                            ( quads, newSt ) =
                                processReverseValues subject property values graphName st
                        in
                        ( acc ++ quads, newSt )
                    )
                    ( [], state )

        _ ->
            ( [], state )


processReverseValues : Term -> String -> Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processReverseValues object property values graphName state =
    case classifyValue values of
        ArrayValue items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( itemSubject, newSt ) =
                            valueToTerm item st
                    in
                    case itemSubject of
                        Just subj ->
                            ( acc
                                ++ [ { subject = subj
                                     , predicate = property
                                     , object = object
                                     , graph = graphName
                                     }
                                   ]
                            , newSt
                            )

                        Nothing ->
                            ( acc, newSt )
                )
                ( [], state )
                items

        _ ->
            ( [], state )


processPropertyValues : Term -> String -> Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processPropertyValues subject property values graphName state =
    case classifyValue values of
        ArrayValue items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( quads, newSt ) =
                            processPropertyValue subject property item graphName st
                    in
                    ( acc ++ quads, newSt )
                )
                ( [], state )
                items

        _ ->
            processPropertyValue subject property values graphName state


processPropertyValue : Term -> String -> Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processPropertyValue subject property value graphName state =
    case classifyValue value of
        ObjectValue dict ->
            if Dict.member "@value" dict then
                let
                    object =
                        valueObjectToTerm dict
                in
                case object of
                    Just obj ->
                        ( [ { subject = subject, predicate = property, object = obj, graph = graphName } ], state )

                    Nothing ->
                        ( [], state )

            else if Dict.member "@list" dict then
                processListValue subject property dict graphName state

            else
                let
                    ( nodeQuads, newState ) =
                        processNode value graphName state

                    nodeSubject =
                        case Dict.get "@id" dict of
                            Just idVal ->
                                case Decode.decodeValue Decode.string idVal of
                                    Ok idStr ->
                                        if String.startsWith "_:" idStr then
                                            BlankNode (String.dropLeft 2 idStr)

                                        else
                                            Iri idStr

                                    Err _ ->
                                        getSubjectFromQuads nodeQuads

                            Nothing ->
                                getSubjectFromQuads nodeQuads

                    linkQuad =
                        { subject = subject, predicate = property, object = nodeSubject, graph = graphName }
                in
                ( linkQuad :: nodeQuads, newState )

        _ ->
            ( [], state )


processListValue : Term -> String -> Dict String Value -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processListValue subject property dict graphName state =
    case Dict.get "@list" dict of
        Just listVal ->
            case classifyValue listVal of
                ArrayValue items ->
                    if List.isEmpty items then
                        ( [ { subject = subject
                            , predicate = property
                            , object = Iri rdfNil
                            , graph = graphName
                            }
                          ]
                        , state
                        )

                    else
                        let
                            ( listHead, quads, finalState ) =
                                buildRdfList items graphName state
                        in
                        ( { subject = subject, predicate = property, object = listHead, graph = graphName } :: quads
                        , finalState
                        )

                _ ->
                    ( [], state )

        Nothing ->
            ( [], state )


buildRdfList : List Value -> Maybe Term -> BlankNodeState -> ( Term, List Quad, BlankNodeState )
buildRdfList items graphName state =
    case items of
        [] ->
            ( Iri rdfNil, [], state )

        item :: rest ->
            let
                ( node, state1 ) =
                    generateBlankNode state

                ( itemQuads, state2 ) =
                    processPropertyValue node rdfFirst item graphName state1

                ( restTerm, restQuads, state3 ) =
                    buildRdfList rest graphName state2

                restQuad =
                    { subject = node, predicate = rdfRest, object = restTerm, graph = graphName }
            in
            ( node, itemQuads ++ restQuad :: restQuads, state3 )


valueObjectToTerm : Dict String Value -> Maybe Term
valueObjectToTerm dict =
    case Dict.get "@value" dict of
        Just val ->
            case classifyValue val of
                NullValue ->
                    Nothing

                StringValue s ->
                    let
                        language =
                            Dict.get "@language" dict
                                |> Maybe.andThen
                                    (\v ->
                                        case Decode.decodeValue Decode.string v of
                                            Ok lang ->
                                                Just lang

                                            Err _ ->
                                                Nothing
                                    )

                        datatype =
                            Dict.get "@type" dict
                                |> Maybe.andThen
                                    (\v ->
                                        case Decode.decodeValue Decode.string v of
                                            Ok dt ->
                                                Just dt

                                            Err _ ->
                                                Nothing
                                    )
                                |> Maybe.withDefault
                                    (if language /= Nothing then
                                        rdfLangString

                                     else
                                        xsdString
                                    )
                    in
                    Just (LiteralTerm { value = s, datatype = datatype, language = language })

                BoolValue b ->
                    Just
                        (LiteralTerm
                            { value =
                                if b then
                                    "true"

                                else
                                    "false"
                            , datatype =
                                Dict.get "@type" dict
                                    |> Maybe.andThen (\v -> Decode.decodeValue Decode.string v |> Result.toMaybe)
                                    |> Maybe.withDefault "http://www.w3.org/2001/XMLSchema#boolean"
                            , language = Nothing
                            }
                        )

                NumberValue n ->
                    let
                        defaultType =
                            if toFloat (round n) == n then
                                "http://www.w3.org/2001/XMLSchema#integer"

                            else
                                "http://www.w3.org/2001/XMLSchema#double"

                        datatype =
                            Dict.get "@type" dict
                                |> Maybe.andThen (\v -> Decode.decodeValue Decode.string v |> Result.toMaybe)
                                |> Maybe.withDefault defaultType

                        valueStr =
                            if datatype == "http://www.w3.org/2001/XMLSchema#integer" then
                                String.fromInt (round n)

                            else
                                formatDouble n
                    in
                    Just
                        (LiteralTerm
                            { value = valueStr
                            , datatype = datatype
                            , language = Nothing
                            }
                        )

                _ ->
                    Nothing

        Nothing ->
            Nothing


valueToTerm : Value -> BlankNodeState -> ( Maybe Term, BlankNodeState )
valueToTerm value state =
    case classifyValue value of
        ObjectValue dict ->
            case Dict.get "@id" dict of
                Just idVal ->
                    case Decode.decodeValue Decode.string idVal of
                        Ok idStr ->
                            if String.startsWith "_:" idStr then
                                ( Just (BlankNode (String.dropLeft 2 idStr)), state )

                            else
                                ( Just (Iri idStr), state )

                        Err _ ->
                            let
                                ( bn, newState ) =
                                    generateBlankNode state
                            in
                            ( Just bn, newState )

                Nothing ->
                    let
                        ( bn, newState ) =
                            generateBlankNode state
                    in
                    ( Just bn, newState )

        _ ->
            ( Nothing, state )


generateBlankNode : BlankNodeState -> ( Term, BlankNodeState )
generateBlankNode state =
    ( BlankNode ("b" ++ String.fromInt state.counter)
    , { state | counter = state.counter + 1 }
    )


getSubjectFromQuads : List Quad -> Term
getSubjectFromQuads quads =
    case quads of
        q :: _ ->
            q.subject

        [] ->
            BlankNode "unknown"


formatDouble : Float -> String
formatDouble n =
    let
        str =
            String.fromFloat n
    in
    if String.contains "." str || String.contains "e" str || String.contains "E" str then
        str

    else
        str ++ ".0"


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
                                Ok f ->
                                    NumberValue f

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
