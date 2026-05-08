module JsonLd.Internal.Canon.Algorithm exposing (CanonicalizationResult, canonicalize)

import Array exposing (Array)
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


canonicalize : (String -> String) -> Dataset -> Result String CanonicalizationResult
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

        nonUniqueCount : Int
        nonUniqueCount =
            Dict.foldl (\_ bnIds n -> n + List.length bnIds) 0 stateAfterUnique.hashToBlankNodes

        budget : Int
        budget =
            max (nonUniqueCount * nonUniqueCount) 1
    in
    assignNDegreeHashes stateAfterUnique budget
        |> Result.map
            (\( stateAfterNDegree, _ ) ->
                { dataset =
                    dataset
                        |> List.map (replaceBlankNodesInQuad stateAfterNDegree.canonicalIssuer)
                        |> List.sortBy Serialize.serializeQuad
                , issuerMap =
                    buildIssuerMap stateAfterNDegree.canonicalIssuer
                }
            )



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


assignNDegreeHashes : State -> Int -> Result String ( State, Int )
assignNDegreeHashes state budget =
    let
        sortedHashes : List ( String, List String )
        sortedHashes =
            Dict.toList state.hashToBlankNodes
                |> List.sortBy Tuple.first
    in
    foldResult
        (\( _, bnIds ) ( accState, calls ) ->
            foldResult
                (\bnId ( results, c ) ->
                    if Issuer.hasId bnId accState.canonicalIssuer then
                        Ok ( results, c )

                    else
                        let
                            tempIssuer : IdentifierIssuer
                            tempIssuer =
                                Issuer.new "b"

                            ( _, tempIssuer2 ) =
                                Issuer.getId bnId tempIssuer
                        in
                        hashNDegreeQuads accState bnId tempIssuer2 c
                            |> Result.map (\r -> ( r :: results, r.remainingCalls ))
                )
                ( [], calls )
                bnIds
                |> Result.map
                    (\( revResults, callsAfter ) ->
                        let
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
                                    (List.sortBy .hash revResults)
                        in
                        ( { accState | canonicalIssuer = newIssuer }, callsAfter )
                    )
        )
        ( state, budget )
        sortedHashes



-- HASH N-DEGREE QUADS (HNDQ)


type alias NDegreeResult =
    { hash : String
    , issuer : IdentifierIssuer
    , remainingCalls : Int
    }


hashNDegreeQuads : State -> String -> IdentifierIssuer -> Int -> Result String NDegreeResult
hashNDegreeQuads state blankNodeId issuer remainingCalls =
    if remainingCalls <= 0 then
        Err "Maximum deep iterations exceeded"

    else
        let
            calls : Int
            calls =
                remainingCalls - 1

            relatedHashMap : Dict String (List String)
            relatedHashMap =
                buildRelatedHashMap state blankNodeId issuer

            sortedHashes : List ( String, List String )
            sortedHashes =
                Dict.toList relatedHashMap
                    |> List.sortBy Tuple.first
        in
        foldResult
            (\( relatedHash, blankNodeList ) ( accParts, accIssuer, accCalls ) ->
                tryPermutations state blankNodeList accIssuer accCalls
                    |> Result.map
                        (\permResults ->
                            ( permResults.path :: relatedHash :: accParts
                            , permResults.issuer
                            , permResults.remainingCalls
                            )
                        )
            )
            ( [], issuer, calls )
            sortedHashes
            |> Result.map
                (\( revParts, finalIssuer, finalCalls ) ->
                    { hash = state.hashAlgorithm (String.concat (List.reverse revParts))
                    , issuer = finalIssuer
                    , remainingCalls = finalCalls
                    }
                )


type alias PermResult =
    { path : String
    , issuer : IdentifierIssuer
    , remainingCalls : Int
    }


tryPermutations : State -> List String -> IdentifierIssuer -> Int -> Result String PermResult
tryPermutations state blankNodeList issuer remainingCalls =
    iteratePermutations state issuer (List.sort blankNodeList)
        { path = "", issuer = issuer, remainingCalls = remainingCalls }


iteratePermutations : State -> IdentifierIssuer -> List String -> PermResult -> Result String PermResult
iteratePermutations state originalIssuer currentPerm best =
    case tryPermutation state currentPerm originalIssuer best.remainingCalls best.path of
        Err e ->
            Err e

        Ok result ->
            let
                newBest : PermResult
                newBest =
                    if best.path == "" || result.path < best.path then
                        result

                    else
                        { best | remainingCalls = result.remainingCalls }
            in
            case nextPermutation currentPerm of
                Nothing ->
                    Ok newBest

                Just next ->
                    iteratePermutations state originalIssuer next newBest


type alias PermStep =
    { path : String
    , issuer : IdentifierIssuer
    , remainingCalls : Int
    , skip : Bool
    }


tryPermutation : State -> List String -> IdentifierIssuer -> Int -> String -> Result String PermResult
tryPermutation state perm issuer remainingCalls bestPath =
    List.foldl
        (\relatedBn result ->
            case result of
                Err _ ->
                    result

                Ok step ->
                    if step.skip then
                        result

                    else
                        let
                            ( canonId, issuerAfterRelated ) =
                                Issuer.getId relatedBn step.issuer

                            newPath : String
                            newPath =
                                step.path ++ canonId
                        in
                        if bestPath /= "" && newPath > bestPath then
                            Ok { step | path = newPath, skip = True }

                        else if Issuer.hasId relatedBn issuer then
                            Ok { step | path = newPath, issuer = issuerAfterRelated }

                        else
                            case hashNDegreeQuads state relatedBn issuerAfterRelated step.remainingCalls of
                                Err e ->
                                    Err e

                                Ok recursiveResult ->
                                    let
                                        pathWithHash : String
                                        pathWithHash =
                                            newPath ++ "<" ++ recursiveResult.hash ++ ">"
                                    in
                                    Ok
                                        { path = pathWithHash
                                        , issuer = recursiveResult.issuer
                                        , remainingCalls = recursiveResult.remainingCalls
                                        , skip = bestPath /= "" && pathWithHash > bestPath
                                        }
        )
        (Ok { path = "", issuer = issuer, remainingCalls = remainingCalls, skip = False })
        perm
        |> Result.map
            (\step ->
                { path = step.path, issuer = step.issuer, remainingCalls = step.remainingCalls }
            )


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


foldResult : (a -> b -> Result e b) -> b -> List a -> Result e b
foldResult f init list =
    case list of
        [] ->
            Ok init

        x :: xs ->
            case f x init of
                Err e ->
                    Err e

                Ok newAcc ->
                    foldResult f newAcc xs



-- LAZY PERMUTATIONS (next-lexicographic-permutation algorithm)


nextPermutation : List comparable -> Maybe (List comparable)
nextPermutation list =
    let
        arr : Array comparable
        arr =
            Array.fromList list
    in
    case findPivot arr (Array.length arr - 2) of
        Nothing ->
            Nothing

        Just ( i, pivotVal ) ->
            Just
                (Array.toList
                    (reverseSuffix (i + 1)
                        (arraySwap i (findSwap arr pivotVal (Array.length arr - 1)) arr)
                    )
                )


findPivot : Array comparable -> Int -> Maybe ( Int, comparable )
findPivot arr i =
    if i < 0 then
        Nothing

    else
        case ( Array.get i arr, Array.get (i + 1) arr ) of
            ( Just a, Just b ) ->
                if a < b then
                    Just ( i, a )

                else
                    findPivot arr (i - 1)

            _ ->
                Nothing


findSwap : Array comparable -> comparable -> Int -> Int
findSwap arr pivotVal j =
    case Array.get j arr of
        Just val ->
            if pivotVal < val then
                j

            else
                findSwap arr pivotVal (j - 1)

        Nothing ->
            j


arraySwap : Int -> Int -> Array a -> Array a
arraySwap i j arr =
    case ( Array.get i arr, Array.get j arr ) of
        ( Just a, Just b ) ->
            arr |> Array.set i b |> Array.set j a

        _ ->
            arr


reverseSuffix : Int -> Array a -> Array a
reverseSuffix start arr =
    reverseSuffixHelp start (Array.length arr - 1) arr


reverseSuffixHelp : Int -> Int -> Array a -> Array a
reverseSuffixHelp lo hi arr =
    if lo >= hi then
        arr

    else
        case ( Array.get lo arr, Array.get hi arr ) of
            ( Just a, Just b ) ->
                reverseSuffixHelp (lo + 1) (hi - 1) (arr |> Array.set lo b |> Array.set hi a)

            _ ->
                arr
