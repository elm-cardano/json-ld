module JsonLd.Internal.Canon.Algorithm exposing (CanonicalizationResult, canonicalize)

import Dict exposing (Dict)
import JsonLd.Internal.Canon.IdentifierIssuer as Issuer exposing (IdentifierIssuer)
import JsonLd.Internal.NQuads.Serialize as Serialize
import JsonLd.Rdf exposing (Dataset, Quad, Term(..))


type alias CanonicalizationResult =
    { dataset : Dataset
    , issuerMap : Dict String String
    }


type alias State =
    { blankNodeToQuads : Dict String (List Quad)
    , hashToBlankNodes : Dict String (List String)
    , canonicalIssuer : IdentifierIssuer
    , hashAlgorithm : String -> String
    }



-- MAIN ALGORITHM


canonicalize : (String -> String) -> Dataset -> CanonicalizationResult
canonicalize hashAlgorithm dataset =
    let
        state : State
        state =
            initialize hashAlgorithm dataset

        stateWithHashes : State
        stateWithHashes =
            computeFirstDegreeHashes state

        stateAfterUnique : State
        stateAfterUnique =
            assignUniqueHashes stateWithHashes

        stateAfterNDegree : State
        stateAfterNDegree =
            assignNDegreeHashes stateAfterUnique

        finalDataset : Dataset
        finalDataset =
            dataset
                |> List.map (replaceBlankNodesInQuad stateAfterNDegree.canonicalIssuer)
                |> List.sortBy Serialize.serializeQuad

        issuerMap : Dict String String
        issuerMap =
            buildIssuerMap stateAfterNDegree.canonicalIssuer
    in
    { dataset = finalDataset, issuerMap = issuerMap }



-- STEP 1-2: INITIALIZATION


initialize : (String -> String) -> Dataset -> State
initialize hashAlgorithm dataset =
    let
        blankNodeToQuads : Dict String (List Quad)
        blankNodeToQuads =
            List.foldl indexQuad Dict.empty dataset
    in
    { blankNodeToQuads = blankNodeToQuads
    , hashToBlankNodes = Dict.empty
    , canonicalIssuer = Issuer.new "c14n"
    , hashAlgorithm = hashAlgorithm
    }


indexQuad : Quad -> Dict String (List Quad) -> Dict String (List Quad)
indexQuad quad acc =
    acc
        |> indexTermQuad quad quad.subject
        |> indexTermQuad quad quad.object
        |> indexGraphQuad quad


indexTermQuad : Quad -> Term -> Dict String (List Quad) -> Dict String (List Quad)
indexTermQuad quad term acc =
    case term of
        BlankNode label ->
            Dict.update label
                (\existing ->
                    Just (quad :: Maybe.withDefault [] existing)
                )
                acc

        _ ->
            acc


indexGraphQuad : Quad -> Dict String (List Quad) -> Dict String (List Quad)
indexGraphQuad quad acc =
    case quad.graph of
        Just (BlankNode label) ->
            Dict.update label
                (\existing ->
                    Just (quad :: Maybe.withDefault [] existing)
                )
                acc

        _ ->
            acc



-- STEP 3: HASH FIRST-DEGREE QUADS


computeFirstDegreeHashes : State -> State
computeFirstDegreeHashes state =
    let
        blankNodeIds : List String
        blankNodeIds =
            Dict.keys state.blankNodeToQuads

        hashToBlankNodes : Dict String (List String)
        hashToBlankNodes =
            List.foldl
                (\bnId acc ->
                    let
                        hash : String
                        hash =
                            hashFirstDegreeQuads state bnId
                    in
                    Dict.update hash
                        (\existing ->
                            Just (bnId :: Maybe.withDefault [] existing)
                        )
                        acc
                )
                Dict.empty
                blankNodeIds
    in
    { state | hashToBlankNodes = hashToBlankNodes }


hashFirstDegreeQuads : State -> String -> String
hashFirstDegreeQuads state refBlankNodeId =
    let
        quads : List Quad
        quads =
            Dict.get refBlankNodeId state.blankNodeToQuads
                |> Maybe.withDefault []

        nquads : String
        nquads =
            quads
                |> List.map (substituteFirstDegree refBlankNodeId)
                |> List.map Serialize.serializeQuad
                |> List.sort
                |> String.concat
    in
    state.hashAlgorithm nquads


substituteFirstDegree : String -> Quad -> Quad
substituteFirstDegree refId quad =
    { subject = substituteTermFirstDegree refId quad.subject
    , predicate = quad.predicate
    , object = substituteTermFirstDegree refId quad.object
    , graph = Maybe.map (substituteTermFirstDegree refId) quad.graph
    }


substituteTermFirstDegree : String -> Term -> Term
substituteTermFirstDegree refId term =
    case term of
        BlankNode label ->
            if label == refId then
                BlankNode "a"

            else
                BlankNode "z"

        _ ->
            term



-- STEP 4: ASSIGN UNIQUE HASHES


assignUniqueHashes : State -> State
assignUniqueHashes state =
    let
        sortedHashes : List ( String, List String )
        sortedHashes =
            Dict.toList state.hashToBlankNodes
                |> List.sortBy Tuple.first
    in
    List.foldl
        (\( hash, bnIds ) accState ->
            if List.length bnIds == 1 then
                case bnIds of
                    [ bnId ] ->
                        let
                            ( _, newIssuer ) =
                                Issuer.getId bnId accState.canonicalIssuer
                        in
                        { accState
                            | canonicalIssuer = newIssuer
                            , hashToBlankNodes = Dict.remove hash accState.hashToBlankNodes
                        }

                    _ ->
                        accState

            else
                accState
        )
        state
        sortedHashes



-- STEP 5: N-DEGREE HASHING


assignNDegreeHashes : State -> State
assignNDegreeHashes state =
    let
        sortedHashes : List ( String, List String )
        sortedHashes =
            Dict.toList state.hashToBlankNodes
                |> List.sortBy Tuple.first
    in
    List.foldl
        (\( _, bnIds ) accState ->
            let
                hashPathResults : List NDegreeResult
                hashPathResults =
                    bnIds
                        |> List.filterMap
                            (\bnId ->
                                if Issuer.hasId bnId accState.canonicalIssuer then
                                    Nothing

                                else
                                    let
                                        tempIssuer : IdentifierIssuer
                                        tempIssuer =
                                            Issuer.new "b"

                                        ( _, tempIssuer2 ) =
                                            Issuer.getId bnId tempIssuer

                                        result : NDegreeResult
                                        result =
                                            hashNDegreeQuads accState bnId tempIssuer2
                                    in
                                    Just result
                            )
                        |> List.sortBy .hash

                newIssuer : IdentifierIssuer
                newIssuer =
                    List.foldl
                        (\result issuer ->
                            List.foldl
                                (\existingId iss ->
                                    Tuple.second (Issuer.getId existingId iss)
                                )
                                issuer
                                (Issuer.issuedOrder result.issuer)
                        )
                        accState.canonicalIssuer
                        hashPathResults
            in
            { accState | canonicalIssuer = newIssuer }
        )
        state
        sortedHashes



-- HASH N-DEGREE QUADS (HNDQ)


type alias NDegreeResult =
    { hash : String
    , issuer : IdentifierIssuer
    }


hashNDegreeQuads : State -> String -> IdentifierIssuer -> NDegreeResult
hashNDegreeQuads state blankNodeId issuer =
    let
        relatedHashMap : Dict String (List String)
        relatedHashMap =
            buildRelatedHashMap state blankNodeId issuer

        sortedHashes : List ( String, List String )
        sortedHashes =
            Dict.toList relatedHashMap
                |> List.sortBy Tuple.first

        ( revParts, finalIssuer ) =
            List.foldl
                (\( relatedHash, blankNodeList ) ( accParts, accIssuer ) ->
                    let
                        permResults : PermResult
                        permResults =
                            tryPermutations state blankNodeList accIssuer
                    in
                    ( permResults.path :: relatedHash :: accParts, permResults.issuer )
                )
                ( [], issuer )
                sortedHashes

        dataToHash : String
        dataToHash =
            String.concat (List.reverse revParts)
    in
    { hash = state.hashAlgorithm dataToHash
    , issuer = finalIssuer
    }


type alias PermResult =
    { path : String
    , issuer : IdentifierIssuer
    }


tryPermutations : State -> List String -> IdentifierIssuer -> PermResult
tryPermutations state blankNodeList issuer =
    let
        perms : List (List String)
        perms =
            permutations blankNodeList
    in
    List.foldl
        (\perm best ->
            let
                result : PermResult
                result =
                    tryPermutation state perm issuer
            in
            if best.path == "" || result.path < best.path then
                result

            else
                best
        )
        { path = "", issuer = issuer }
        perms


tryPermutation : State -> List String -> IdentifierIssuer -> PermResult
tryPermutation state perm issuer =
    let
        ( path, resultIssuer, _ ) =
            List.foldl
                (\relatedBn ( accPath, accIssuer, skip ) ->
                    if skip then
                        ( accPath, accIssuer, True )

                    else
                        let
                            ( canonId, issuerAfterRelated ) =
                                Issuer.getId relatedBn accIssuer

                            newPath : String
                            newPath =
                                accPath ++ canonId
                        in
                        if Issuer.hasId relatedBn issuer then
                            ( newPath, issuerAfterRelated, False )

                        else
                            let
                                recursiveResult : NDegreeResult
                                recursiveResult =
                                    hashNDegreeQuads state relatedBn issuerAfterRelated
                            in
                            ( newPath ++ "<" ++ recursiveResult.hash ++ ">"
                            , recursiveResult.issuer
                            , False
                            )
                )
                ( "", issuer, False )
                perm
    in
    { path = path, issuer = resultIssuer }


buildRelatedHashMap : State -> String -> IdentifierIssuer -> Dict String (List String)
buildRelatedHashMap state blankNodeId issuer =
    let
        quads : List Quad
        quads =
            Dict.get blankNodeId state.blankNodeToQuads
                |> Maybe.withDefault []
    in
    List.foldl
        (\quad acc ->
            acc
                |> addRelatedIfBlank state blankNodeId issuer quad.subject "s" quad
                |> addRelatedIfBlank state blankNodeId issuer quad.object "o" quad
                |> addRelatedGraphIfBlank state blankNodeId issuer quad
        )
        Dict.empty
        quads


addRelatedIfBlank :
    State
    -> String
    -> IdentifierIssuer
    -> Term
    -> String
    -> Quad
    -> Dict String (List String)
    -> Dict String (List String)
addRelatedIfBlank state refId issuer term position sourceQuad acc =
    case term of
        BlankNode label ->
            if label /= refId then
                let
                    hash : String
                    hash =
                        hashRelatedBlankNode state label sourceQuad issuer position
                in
                Dict.update hash
                    (\existing ->
                        Just (label :: Maybe.withDefault [] existing)
                    )
                    acc

            else
                acc

        _ ->
            acc


addRelatedGraphIfBlank : State -> String -> IdentifierIssuer -> Quad -> Dict String (List String) -> Dict String (List String)
addRelatedGraphIfBlank state refId issuer quad acc =
    case quad.graph of
        Just (BlankNode label) ->
            if label /= refId then
                let
                    hash : String
                    hash =
                        hashRelatedBlankNode state label quad issuer "g"
                in
                Dict.update hash
                    (\existing ->
                        Just (label :: Maybe.withDefault [] existing)
                    )
                    acc

            else
                acc

        _ ->
            acc


hashRelatedBlankNode : State -> String -> Quad -> IdentifierIssuer -> String -> String
hashRelatedBlankNode state relatedId quad issuer position =
    let
        identifierPart : String
        identifierPart =
            case Issuer.getExistingId relatedId issuer of
                Just canonId ->
                    canonId

                Nothing ->
                    hashFirstDegreeQuads state relatedId

        input : String
        input =
            position
                ++ (if position /= "g" then
                        "<" ++ quad.predicate ++ ">"

                    else
                        ""
                   )
                ++ identifierPart
    in
    state.hashAlgorithm input



-- STEP 6: REPLACE AND SERIALIZE


replaceBlankNodesInQuad : IdentifierIssuer -> Quad -> Quad
replaceBlankNodesInQuad issuer quad =
    { subject = replaceBlankNodeTerm issuer quad.subject
    , predicate = quad.predicate
    , object = replaceBlankNodeTerm issuer quad.object
    , graph = Maybe.map (replaceBlankNodeTerm issuer) quad.graph
    }


replaceBlankNodeTerm : IdentifierIssuer -> Term -> Term
replaceBlankNodeTerm issuer term =
    case term of
        BlankNode label ->
            case Issuer.getExistingId label issuer of
                Just canonId ->
                    BlankNode (String.dropLeft 2 canonId)

                Nothing ->
                    term

        _ ->
            term


buildIssuerMap : IdentifierIssuer -> Dict String String
buildIssuerMap issuer =
    Issuer.issuedOrder issuer
        |> List.filterMap
            (\oldId ->
                Issuer.getExistingId oldId issuer
                    |> Maybe.map (\newId -> ( oldId, newId ))
            )
        |> Dict.fromList



-- HELPERS


permutations : List a -> List (List a)
permutations list =
    case list of
        [] ->
            [ [] ]

        _ ->
            List.concatMap
                (\item ->
                    permutations (removeFirst item list)
                        |> List.map (\rest -> item :: rest)
                )
                list


removeFirst : a -> List a -> List a
removeFirst target list =
    case list of
        [] ->
            []

        x :: xs ->
            if x == target then
                xs

            else
                x :: removeFirst target xs
