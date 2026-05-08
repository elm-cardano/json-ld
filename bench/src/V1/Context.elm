module V1.Context exposing
    ( ActiveContext
    , TermDefinition
    , emptyContext
    , expandIri
    , getTermDefinition
    )

import Dict exposing (Dict)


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


expandIri : ActiveContext -> String -> { vocab : Bool, documentRelative : Bool } -> String
expandIri activeContext value options =
    if isKeyword value then
        value

    else if String.startsWith "@" value then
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
                String.left (String.indexes ":" base |> List.head |> Maybe.withDefault 0) base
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
                case String.indexes "/" base |> List.reverse |> List.head of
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
            case String.indexes "/" afterScheme of
                slashIdx :: _ ->
                    String.left (idx + 3 + slashIdx) uri

                [] ->
                    uri

        [] ->
            uri


isKeyword : String -> Bool
isKeyword value =
    List.member value
        [ "@base"
        , "@container"
        , "@context"
        , "@direction"
        , "@graph"
        , "@id"
        , "@import"
        , "@included"
        , "@index"
        , "@json"
        , "@language"
        , "@list"
        , "@nest"
        , "@none"
        , "@prefix"
        , "@propagate"
        , "@protected"
        , "@reverse"
        , "@set"
        , "@type"
        , "@value"
        , "@version"
        , "@vocab"
        ]
