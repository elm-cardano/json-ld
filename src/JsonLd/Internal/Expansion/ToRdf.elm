module JsonLd.Internal.Expansion.ToRdf exposing (toRdf)

import Dict exposing (Dict)
import JsonLd.Internal.JsonValue exposing (JsonValue(..))
import JsonLd.Rdf exposing (Dataset, Quad, Term(..), rdfFirst, rdfLangString, rdfNil, rdfRest, rdfType, xsdString)


type alias BlankNodeState =
    { counter : Int }


toRdf : JsonValue -> Dataset
toRdf expandedDoc =
    let
        ( quads, _ ) =
            case expandedDoc of
                JArray items ->
                    List.foldl
                        (\item ( acc, state ) ->
                            let
                                ( newQuads, newState ) =
                                    processNode item Nothing state
                            in
                            ( newQuads :: acc, newState )
                        )
                        ( [], { counter = 0 } )
                        items
                        |> Tuple.mapFirst (List.concat << List.reverse)

                JObject _ ->
                    processNode expandedDoc Nothing { counter = 0 }

                _ ->
                    ( [], { counter = 0 } )
    in
    quads


processNode : JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processNode node graphName state =
    case node of
        JObject dict ->
            processNodeObject dict graphName state

        _ ->
            ( [], state )


processNodeObject : Dict String JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processNodeObject dict graphName state =
    let
        ( subject, state1 ) =
            case Dict.get "@id" dict of
                Just (JString idStr) ->
                    if String.startsWith "_:" idStr then
                        ( BlankNode (String.dropLeft 2 idStr), state )

                    else
                        ( Iri idStr, state )

                _ ->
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


processGraphValue : JsonValue -> Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processGraphValue graphVal graphLabel state =
    case graphVal of
        JArray items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( quads, newSt ) =
                            processNode item (Just graphLabel) st
                    in
                    ( quads :: acc, newSt )
                )
                ( [], state )
                items
                |> Tuple.mapFirst (List.concat << List.reverse)

        _ ->
            processNode graphVal (Just graphLabel) state


processProperties : Term -> Dict String JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processProperties subject dict graphName state =
    let
        ( revChunks, finalSt ) =
            dict
                |> Dict.foldl
                    (\property values ( acc, st ) ->
                        if property == "@id" || property == "@context" || property == "@graph" then
                            ( acc, st )

                        else if property == "@type" then
                            ( processTypeProperty subject values graphName :: acc, st )

                        else if property == "@reverse" then
                            let
                                ( reverseQuads, newSt ) =
                                    processReverseProperty subject values graphName st
                            in
                            ( reverseQuads :: acc, newSt )

                        else if String.startsWith "@" property then
                            ( acc, st )

                        else
                            let
                                ( quads, newSt ) =
                                    processPropertyValues subject property values graphName st
                            in
                            ( quads :: acc, newSt )
                    )
                    ( [], state )
    in
    ( List.concat (List.reverse revChunks), finalSt )


processTypeProperty : Term -> JsonValue -> Maybe Term -> List Quad
processTypeProperty subject typeVal graphName =
    let
        types : List String
        types =
            case typeVal of
                JArray items ->
                    List.filterMap
                        (\item ->
                            case item of
                                JString s ->
                                    Just s

                                _ ->
                                    Nothing
                        )
                        items

                JString s ->
                    [ s ]

                _ ->
                    []
    in
    types
        |> List.filter isAbsoluteIri
        |> List.map
            (\typeIri ->
                { subject = subject
                , predicate = rdfType
                , object = Iri typeIri
                , graph = graphName
                }
            )


processReverseProperty : Term -> JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processReverseProperty subject reverseVal graphName state =
    case reverseVal of
        JObject reverseDict ->
            let
                ( revChunks, finalSt ) =
                    reverseDict
                        |> Dict.foldl
                            (\property values ( acc, st ) ->
                                let
                                    ( quads, newSt ) =
                                        processReverseValues subject property values graphName st
                                in
                                ( quads :: acc, newSt )
                            )
                            ( [], state )
            in
            ( List.concat (List.reverse revChunks), finalSt )

        _ ->
            ( [], state )


processReverseValues : Term -> String -> JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processReverseValues object property values graphName state =
    case values of
        JArray items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( itemSubject, newSt ) =
                            valueToTerm item st
                    in
                    case itemSubject of
                        Just subj ->
                            ( { subject = subj
                              , predicate = property
                              , object = object
                              , graph = graphName
                              }
                                :: acc
                            , newSt
                            )

                        Nothing ->
                            ( acc, newSt )
                )
                ( [], state )
                items
                |> Tuple.mapFirst List.reverse

        _ ->
            ( [], state )


processPropertyValues : Term -> String -> JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processPropertyValues subject property values graphName state =
    case values of
        JArray items ->
            List.foldl
                (\item ( acc, st ) ->
                    let
                        ( quads, newSt ) =
                            processPropertyValue subject property item graphName st
                    in
                    ( quads :: acc, newSt )
                )
                ( [], state )
                items
                |> Tuple.mapFirst (List.concat << List.reverse)

        _ ->
            processPropertyValue subject property values graphName state


processPropertyValue : Term -> String -> JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processPropertyValue subject property value graphName state =
    case value of
        JObject dict ->
            if Dict.member "@value" dict then
                let
                    object : Maybe Term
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

                    nodeSubject : Term
                    nodeSubject =
                        case Dict.get "@id" dict of
                            Just (JString idStr) ->
                                if String.startsWith "_:" idStr then
                                    BlankNode (String.dropLeft 2 idStr)

                                else
                                    Iri idStr

                            _ ->
                                getSubjectFromQuads nodeQuads

                    linkQuad : Quad
                    linkQuad =
                        { subject = subject, predicate = property, object = nodeSubject, graph = graphName }
                in
                ( linkQuad :: nodeQuads, newState )

        _ ->
            ( [], state )


processListValue : Term -> String -> Dict String JsonValue -> Maybe Term -> BlankNodeState -> ( List Quad, BlankNodeState )
processListValue subject property dict graphName state =
    case Dict.get "@list" dict of
        Just (JArray items) ->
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


buildRdfList : List JsonValue -> Maybe Term -> BlankNodeState -> ( Term, List Quad, BlankNodeState )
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

                restQuad : Quad
                restQuad =
                    { subject = node, predicate = rdfRest, object = restTerm, graph = graphName }
            in
            ( node, itemQuads ++ restQuad :: restQuads, state3 )


valueObjectToTerm : Dict String JsonValue -> Maybe Term
valueObjectToTerm dict =
    case Dict.get "@value" dict of
        Just JNull ->
            Nothing

        Just (JString s) ->
            let
                language : Maybe String
                language =
                    Dict.get "@language" dict
                        |> Maybe.andThen
                            (\v ->
                                case v of
                                    JString lang ->
                                        Just lang

                                    _ ->
                                        Nothing
                            )

                datatype : String
                datatype =
                    Dict.get "@type" dict
                        |> Maybe.andThen
                            (\v ->
                                case v of
                                    JString dt ->
                                        Just dt

                                    _ ->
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

        Just (JBool b) ->
            Just
                (LiteralTerm
                    { value =
                        if b then
                            "true"

                        else
                            "false"
                    , datatype =
                        Dict.get "@type" dict
                            |> Maybe.andThen
                                (\v ->
                                    case v of
                                        JString dt ->
                                            Just dt

                                        _ ->
                                            Nothing
                                )
                            |> Maybe.withDefault "http://www.w3.org/2001/XMLSchema#boolean"
                    , language = Nothing
                    }
                )

        Just (JNumber n) ->
            let
                defaultType : String
                defaultType =
                    if toFloat (round n) == n then
                        "http://www.w3.org/2001/XMLSchema#integer"

                    else
                        "http://www.w3.org/2001/XMLSchema#double"

                datatype : String
                datatype =
                    Dict.get "@type" dict
                        |> Maybe.andThen
                            (\v ->
                                case v of
                                    JString dt ->
                                        Just dt

                                    _ ->
                                        Nothing
                            )
                        |> Maybe.withDefault defaultType

                valueStr : String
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


valueToTerm : JsonValue -> BlankNodeState -> ( Maybe Term, BlankNodeState )
valueToTerm value state =
    case value of
        JObject dict ->
            case Dict.get "@id" dict of
                Just (JString idStr) ->
                    if String.startsWith "_:" idStr then
                        ( Just (BlankNode (String.dropLeft 2 idStr)), state )

                    else
                        ( Just (Iri idStr), state )

                _ ->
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


isAbsoluteIri : String -> Bool
isAbsoluteIri s =
    String.contains "://" s || String.startsWith "urn:" s


formatDouble : Float -> String
formatDouble n =
    let
        str : String
        str =
            String.fromFloat n
    in
    if String.contains "." str || String.contains "e" str || String.contains "E" str then
        str

    else
        str ++ ".0"
