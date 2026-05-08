module IdentifierIssuerTest exposing (suite)

import Expect
import JsonLd.Internal.Canon.IdentifierIssuer as Issuer
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "IdentifierIssuer"
        [ newTests
        , getIdTests
        , hasIdTests
        , getExistingIdTests
        , issuedOrderTests
        ]


newTests : Test
newTests =
    describe "new"
        [ test "fresh issuer has no issued IDs" <|
            \_ ->
                Issuer.new "c14n"
                    |> Issuer.issuedOrder
                    |> Expect.equal []
        , test "fresh issuer does not recognize any ID" <|
            \_ ->
                Issuer.new "c14n"
                    |> Issuer.hasId "anything"
                    |> Expect.equal False
        ]


getIdTests : Test
getIdTests =
    describe "getId"
        [ test "first issued ID uses counter 0" <|
            \_ ->
                let
                    ( id, _ ) =
                        Issuer.getId "x" (Issuer.new "c14n")
                in
                id |> Expect.equal "_:c14n0"
        , test "second issued ID uses counter 1" <|
            \_ ->
                let
                    ( _, issuer1 ) =
                        Issuer.getId "x" (Issuer.new "c14n")

                    ( id, _ ) =
                        Issuer.getId "y" issuer1
                in
                id |> Expect.equal "_:c14n1"
        , test "requesting same ID again returns same canonical ID" <|
            \_ ->
                let
                    ( first, issuer1 ) =
                        Issuer.getId "x" (Issuer.new "c14n")

                    ( second, _ ) =
                        Issuer.getId "x" issuer1
                in
                Expect.equal first second
        , test "requesting same ID again does not advance counter" <|
            \_ ->
                let
                    ( _, issuer1 ) =
                        Issuer.getId "x" (Issuer.new "c14n")

                    ( _, issuer2 ) =
                        Issuer.getId "x" issuer1

                    ( nextId, _ ) =
                        Issuer.getId "y" issuer2
                in
                nextId |> Expect.equal "_:c14n1"
        , test "uses the prefix from new" <|
            \_ ->
                let
                    ( id, _ ) =
                        Issuer.getId "x" (Issuer.new "b")
                in
                id |> Expect.equal "_:b0"
        ]


hasIdTests : Test
hasIdTests =
    describe "hasId"
        [ test "returns False for unknown ID" <|
            \_ ->
                Issuer.new "c14n"
                    |> Issuer.hasId "x"
                    |> Expect.equal False
        , test "returns True after ID is issued" <|
            \_ ->
                let
                    ( _, issuer ) =
                        Issuer.getId "x" (Issuer.new "c14n")
                in
                Issuer.hasId "x" issuer
                    |> Expect.equal True
        , test "returns False for a different ID" <|
            \_ ->
                let
                    ( _, issuer ) =
                        Issuer.getId "x" (Issuer.new "c14n")
                in
                Issuer.hasId "y" issuer
                    |> Expect.equal False
        ]


getExistingIdTests : Test
getExistingIdTests =
    describe "getExistingId"
        [ test "returns Nothing for unknown ID" <|
            \_ ->
                Issuer.new "c14n"
                    |> Issuer.getExistingId "x"
                    |> Expect.equal Nothing
        , test "returns Just canonical ID after issuance" <|
            \_ ->
                let
                    ( _, issuer ) =
                        Issuer.getId "x" (Issuer.new "c14n")
                in
                Issuer.getExistingId "x" issuer
                    |> Expect.equal (Just "_:c14n0")
        ]


issuedOrderTests : Test
issuedOrderTests =
    describe "issuedOrder"
        [ test "preserves insertion order" <|
            \_ ->
                let
                    ( _, issuer1 ) =
                        Issuer.getId "b" (Issuer.new "c14n")

                    ( _, issuer2 ) =
                        Issuer.getId "a" issuer1

                    ( _, issuer3 ) =
                        Issuer.getId "c" issuer2
                in
                Issuer.issuedOrder issuer3
                    |> Expect.equal [ "b", "a", "c" ]
        , test "duplicate getId does not duplicate order" <|
            \_ ->
                let
                    ( _, issuer1 ) =
                        Issuer.getId "x" (Issuer.new "c14n")

                    ( _, issuer2 ) =
                        Issuer.getId "x" issuer1

                    ( _, issuer3 ) =
                        Issuer.getId "y" issuer2
                in
                Issuer.issuedOrder issuer3
                    |> Expect.equal [ "x", "y" ]
        ]
