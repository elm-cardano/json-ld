module JsonLd.Internal.Expansion.Context exposing
    ( ActiveContext
    , TermDefinition
    , emptyContext
    , expandIri
    , getTermDefinition
    , processContext
    )

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Value)


type alias ActiveContext =
    { termDefinitions : Dict String TermDefinition
    , baseIri : Maybe String
    , vocabularyMapping : Maybe String
    , defaultLanguage : Maybe String
    }


type alias TermDefinition =
    { iriMapping : String
    , reverse : Bool
    , typeMapping : Maybe String
    , languageMapping : Maybe (Maybe String)
    , containerMapping : List String
    , protected : Bool
    , prefixFlag : Bool
    , scopedContext : Maybe Value
    }


emptyContext : ActiveContext
emptyContext =
    { termDefinitions = Dict.empty
    , baseIri = Nothing
    , vocabularyMapping = Nothing
    , defaultLanguage = Nothing
    }


getTermDefinition : String -> ActiveContext -> Maybe TermDefinition
getTermDefinition term ctx =
    Dict.get term ctx.termDefinitions


processContext : ActiveContext -> Value -> Result String ActiveContext
processContext activeContext contextValue =
    case Decode.decodeValue Decode.string contextValue of
        Ok url ->
            Err ("Remote context URLs are not supported: " ++ url)

        Err _ ->
            case Decode.decodeValue (Decode.nullable (Decode.dict Decode.value)) contextValue of
                Ok Nothing ->
                    Ok emptyContext

                Ok (Just contextDict) ->
                    processContextObject activeContext contextDict

                Err _ ->
                    case Decode.decodeValue (Decode.list Decode.value) contextValue of
                        Ok contextList ->
                            List.foldl
                                (\item result ->
                                    result |> Result.andThen (\ctx -> processContext ctx item)
                                )
                                (Ok activeContext)
                                contextList

                        Err _ ->
                            Err "Invalid @context value"


processContextObject : ActiveContext -> Dict String Value -> Result String ActiveContext
processContextObject activeContext contextDict =
    let
        ctxWithVocab : ActiveContext
        ctxWithVocab =
            case Dict.get "@vocab" contextDict of
                Just vocabVal ->
                    case Decode.decodeValue Decode.string vocabVal of
                        Ok vocab ->
                            { activeContext | vocabularyMapping = Just vocab }

                        Err _ ->
                            case Decode.decodeValue (Decode.null ()) vocabVal of
                                Ok () ->
                                    { activeContext | vocabularyMapping = Nothing }

                                Err _ ->
                                    activeContext

                Nothing ->
                    activeContext

        ctxWithBase : ActiveContext
        ctxWithBase =
            case Dict.get "@base" contextDict of
                Just baseVal ->
                    case Decode.decodeValue Decode.string baseVal of
                        Ok base ->
                            { ctxWithVocab | baseIri = Just base }

                        Err _ ->
                            case Decode.decodeValue (Decode.null ()) baseVal of
                                Ok () ->
                                    { ctxWithVocab | baseIri = Nothing }

                                Err _ ->
                                    ctxWithVocab

                Nothing ->
                    ctxWithVocab

        ctxWithLang : ActiveContext
        ctxWithLang =
            case Dict.get "@language" contextDict of
                Just langVal ->
                    case Decode.decodeValue Decode.string langVal of
                        Ok lang ->
                            { ctxWithBase | defaultLanguage = Just (String.toLower lang) }

                        Err _ ->
                            case Decode.decodeValue (Decode.null ()) langVal of
                                Ok () ->
                                    { ctxWithBase | defaultLanguage = Nothing }

                                Err _ ->
                                    ctxWithBase

                Nothing ->
                    ctxWithBase

        termEntries : List ( String, Value )
        termEntries =
            contextDict
                |> Dict.toList
                |> List.filter
                    (\( key, _ ) ->
                        not (String.startsWith "@" key)
                    )

        ( simpleTerms, complexTerms ) =
            List.partition
                (\( _, val ) ->
                    case Decode.decodeValue Decode.string val of
                        Ok _ ->
                            True

                        Err _ ->
                            case Decode.decodeValue (Decode.null ()) val of
                                Ok () ->
                                    True

                                Err _ ->
                                    False
                )
                termEntries

        foldTerms : List ( String, Value ) -> Result String ActiveContext -> Result String ActiveContext
        foldTerms entries acc =
            List.foldl
                (\( term, definition ) result ->
                    result
                        |> Result.andThen
                            (\ctx ->
                                createTermDefinition ctx term definition
                            )
                )
                acc
                entries
    in
    foldTerms complexTerms (foldTerms simpleTerms (Ok ctxWithLang))


createTermDefinition : ActiveContext -> String -> Value -> Result String ActiveContext
createTermDefinition activeContext term definition =
    case Decode.decodeValue (Decode.null ()) definition of
        Ok () ->
            Ok { activeContext | termDefinitions = Dict.remove term activeContext.termDefinitions }

        Err _ ->
            case Decode.decodeValue Decode.string definition of
                Ok iriStr ->
                    let
                        expandedIri : String
                        expandedIri =
                            expandIri activeContext iriStr { vocab = True, documentRelative = False }

                        termDef : TermDefinition
                        termDef =
                            { iriMapping = expandedIri
                            , reverse = False
                            , typeMapping = Nothing
                            , languageMapping = Nothing
                            , containerMapping = []
                            , protected = False
                            , prefixFlag = isPrefixCandidate term
                            , scopedContext = Nothing
                            }
                    in
                    Ok { activeContext | termDefinitions = Dict.insert term termDef activeContext.termDefinitions }

                Err _ ->
                    case Decode.decodeValue (Decode.dict Decode.value) definition of
                        Ok defDict ->
                            createTermDefinitionFromObject activeContext term defDict

                        Err _ ->
                            Err ("Invalid term definition for: " ++ term)


createTermDefinitionFromObject : ActiveContext -> String -> Dict String Value -> Result String ActiveContext
createTermDefinitionFromObject activeContext term defDict =
    let
        reverse : Bool
        reverse =
            Dict.get "@reverse" defDict
                |> Maybe.andThen
                    (\v ->
                        case Decode.decodeValue Decode.string v of
                            Ok _ ->
                                Just True

                            Err _ ->
                                Nothing
                    )
                |> Maybe.withDefault False

        iriMapping : String
        iriMapping =
            if reverse then
                Dict.get "@reverse" defDict
                    |> Maybe.andThen
                        (\v ->
                            case Decode.decodeValue Decode.string v of
                                Ok s ->
                                    Just (expandIri activeContext s { vocab = True, documentRelative = False })

                                Err _ ->
                                    Nothing
                        )
                    |> Maybe.withDefault term

            else
                Dict.get "@id" defDict
                    |> Maybe.andThen
                        (\v ->
                            case Decode.decodeValue Decode.string v of
                                Ok s ->
                                    Just (expandIri activeContext s { vocab = True, documentRelative = False })

                                Err _ ->
                                    Nothing
                        )
                    |> Maybe.withDefault (expandIri activeContext term { vocab = True, documentRelative = False })

        typeMapping : Maybe String
        typeMapping =
            Dict.get "@type" defDict
                |> Maybe.andThen
                    (\v ->
                        case Decode.decodeValue Decode.string v of
                            Ok s ->
                                Just (expandIri activeContext s { vocab = True, documentRelative = False })

                            Err _ ->
                                Nothing
                    )

        languageMapping : Maybe (Maybe String)
        languageMapping =
            Dict.get "@language" defDict
                |> Maybe.andThen
                    (\v ->
                        case Decode.decodeValue (Decode.null ()) v of
                            Ok () ->
                                Just (Just Nothing)

                            Err _ ->
                                case Decode.decodeValue Decode.string v of
                                    Ok s ->
                                        Just (Just (Just (String.toLower s)))

                                    Err _ ->
                                        Nothing
                    )
                |> Maybe.withDefault Nothing

        containerMapping : List String
        containerMapping =
            Dict.get "@container" defDict
                |> Maybe.andThen
                    (\v ->
                        case Decode.decodeValue Decode.string v of
                            Ok s ->
                                Just [ s ]

                            Err _ ->
                                case Decode.decodeValue (Decode.list Decode.string) v of
                                    Ok list ->
                                        Just list

                                    Err _ ->
                                        Nothing
                    )
                |> Maybe.withDefault []

        scopedContext : Maybe Value
        scopedContext =
            Dict.get "@context" defDict

        termDef : TermDefinition
        termDef =
            { iriMapping = iriMapping
            , reverse = reverse
            , typeMapping = typeMapping
            , languageMapping = languageMapping
            , containerMapping = containerMapping
            , protected = False
            , prefixFlag = isPrefixCandidate term
            , scopedContext = scopedContext
            }
    in
    Ok { activeContext | termDefinitions = Dict.insert term termDef activeContext.termDefinitions }


expandIri : ActiveContext -> String -> { vocab : Bool, documentRelative : Bool } -> String
expandIri activeContext value options =
    if String.startsWith "@" value then
        value

    else
        case Dict.get value activeContext.termDefinitions of
            Just termDef ->
                if not (String.isEmpty termDef.iriMapping) then
                    termDef.iriMapping

                else
                    value

            Nothing ->
                case splitCompactIri value of
                    Just ( prefix, suffix ) ->
                        case Dict.get prefix activeContext.termDefinitions of
                            Just prefixDef ->
                                prefixDef.iriMapping ++ suffix

                            Nothing ->
                                value

                    Nothing ->
                        if options.vocab then
                            case activeContext.vocabularyMapping of
                                Just vocab ->
                                    vocab ++ value

                                Nothing ->
                                    value

                        else if options.documentRelative then
                            case activeContext.baseIri of
                                Just base ->
                                    resolveIri base value

                                Nothing ->
                                    value

                        else
                            value


splitCompactIri : String -> Maybe ( String, String )
splitCompactIri value =
    case String.indexes ":" value of
        [] ->
            Nothing

        firstColon :: _ ->
            if firstColon > 0 && not (String.startsWith "//" (String.dropLeft (firstColon + 1) value)) then
                Just
                    ( String.left firstColon value
                    , String.dropLeft (firstColon + 1) value
                    )

            else
                Nothing


resolveIri : String -> String -> String
resolveIri base relative =
    if String.startsWith "http://" relative || String.startsWith "https://" relative then
        relative

    else if String.startsWith "//" relative then
        let
            scheme : String
            scheme =
                String.left (firstIndexOf ':' base |> Maybe.withDefault 0) base
        in
        scheme ++ ":" ++ relative

    else if String.startsWith "/" relative then
        let
            authority : String
            authority =
                getAuthority base
        in
        authority ++ relative

    else if relative == "" then
        base

    else
        let
            baseUpToLastSlash : String
            baseUpToLastSlash =
                case lastIndexOf '/' base of
                    Just idx ->
                        String.left (idx + 1) base

                    Nothing ->
                        base ++ "/"
        in
        baseUpToLastSlash ++ relative


getAuthority : String -> String
getAuthority uri =
    case String.indexes "://" uri of
        idx :: _ ->
            let
                afterScheme : String
                afterScheme =
                    String.dropLeft (idx + 3) uri
            in
            case firstIndexOf '/' afterScheme of
                Just slashIdx ->
                    String.left (idx + 3 + slashIdx) uri

                Nothing ->
                    uri

        [] ->
            uri


firstIndexOf : Char -> String -> Maybe Int
firstIndexOf target str =
    firstIndexOfHelp target 0 (String.toList str)


firstIndexOfHelp : Char -> Int -> List Char -> Maybe Int
firstIndexOfHelp target idx chars =
    case chars of
        [] ->
            Nothing

        c :: rest ->
            if c == target then
                Just idx

            else
                firstIndexOfHelp target (idx + 1) rest


lastIndexOf : Char -> String -> Maybe Int
lastIndexOf target str =
    String.foldl
        (\c ( i, found ) ->
            if c == target then
                ( i + 1, Just i )

            else
                ( i + 1, found )
        )
        ( 0, Nothing )
        str
        |> Tuple.second


isPrefixCandidate : String -> Bool
isPrefixCandidate term =
    not (String.contains ":" term || String.contains "/" term || String.contains "?" term)
