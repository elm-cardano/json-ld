module JsonLd.Internal.Canon.IdentifierIssuer exposing
    ( IdentifierIssuer
    , new
    , getId
    , hasId
    , getExistingId
    , copy
    , issuedOrder
    )

import Dict exposing (Dict)


type IdentifierIssuer
    = IdentifierIssuer
        { prefix : String
        , counter : Int
        , issued : Dict String String
        , order : List String
        }


new : String -> IdentifierIssuer
new prefix =
    IdentifierIssuer
        { prefix = prefix
        , counter = 0
        , issued = Dict.empty
        , order = []
        }


getId : String -> IdentifierIssuer -> ( String, IdentifierIssuer )
getId existingId (IdentifierIssuer state) =
    case Dict.get existingId state.issued of
        Just id ->
            ( id, IdentifierIssuer state )

        Nothing ->
            let
                newId =
                    "_:" ++ state.prefix ++ String.fromInt state.counter
            in
            ( newId
            , IdentifierIssuer
                { state
                    | counter = state.counter + 1
                    , issued = Dict.insert existingId newId state.issued
                    , order = state.order ++ [ existingId ]
                }
            )


hasId : String -> IdentifierIssuer -> Bool
hasId existingId (IdentifierIssuer state) =
    Dict.member existingId state.issued


getExistingId : String -> IdentifierIssuer -> Maybe String
getExistingId existingId (IdentifierIssuer state) =
    Dict.get existingId state.issued


copy : IdentifierIssuer -> IdentifierIssuer
copy (IdentifierIssuer state) =
    IdentifierIssuer
        { prefix = state.prefix
        , counter = state.counter
        , issued = state.issued
        , order = state.order
        }


issuedOrder : IdentifierIssuer -> List String
issuedOrder (IdentifierIssuer state) =
    state.order
