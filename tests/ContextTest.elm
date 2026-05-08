module ContextTest exposing (suite)

import Dict
import Expect
import Json.Encode as Encode
import JsonLd.Internal.Expansion.Context as Context exposing (ActiveContext, TermDefinition)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Context"
        [ expandIriTests
        , processContextTests
        ]


expandIriTests : Test
expandIriTests =
    describe "expandIri"
        [ describe "keywords pass through unchanged"
            (List.map
                (\kw ->
                    test kw <|
                        \_ ->
                            Context.expandIri Context.emptyContext kw { vocab = True, documentRelative = False }
                                |> Expect.equal kw
                )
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
            )
        , test "unknown @-prefixed term passes through" <|
            \_ ->
                Context.expandIri Context.emptyContext "@unknown" { vocab = True, documentRelative = False }
                    |> Expect.equal "@unknown"
        , test "term with matching definition returns its IRI mapping" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        contextWithTerm "name" "http://schema.org/name"
                in
                Context.expandIri ctx "name" { vocab = True, documentRelative = False }
                    |> Expect.equal "http://schema.org/name"
        , test "compact IRI with known prefix expands" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        contextWithTerm "foaf" "http://xmlns.com/foaf/0.1/"
                in
                Context.expandIri ctx "foaf:name" { vocab = True, documentRelative = False }
                    |> Expect.equal "http://xmlns.com/foaf/0.1/name"
        , test "compact IRI with unknown prefix passes through" <|
            \_ ->
                Context.expandIri Context.emptyContext "unknown:thing" { vocab = True, documentRelative = False }
                    |> Expect.equal "unknown:thing"
        , test "vocab=True prepends vocabulary mapping" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        { emptyCtx | vocabularyMapping = Just "http://schema.org/" }
                in
                Context.expandIri ctx "name" { vocab = True, documentRelative = False }
                    |> Expect.equal "http://schema.org/name"
        , test "vocab=False does not use vocabulary mapping" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        { emptyCtx | vocabularyMapping = Just "http://schema.org/" }
                in
                Context.expandIri ctx "name" { vocab = False, documentRelative = False }
                    |> Expect.equal "name"
        , test "documentRelative=True resolves against base IRI" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        { emptyCtx | baseIri = Just "http://example.org/" }
                in
                Context.expandIri ctx "thing" { vocab = False, documentRelative = True }
                    |> Expect.equal "http://example.org/thing"
        , test "absolute IRI is not modified by base" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        { emptyCtx | baseIri = Just "http://example.org/" }
                in
                Context.expandIri ctx "http://other.org/x" { vocab = False, documentRelative = True }
                    |> Expect.equal "http://other.org/x"
        , test "full IRI (with ://) is not treated as compact IRI" <|
            \_ ->
                Context.expandIri Context.emptyContext "http://example.org/thing" { vocab = True, documentRelative = False }
                    |> Expect.equal "http://example.org/thing"
        ]


processContextTests : Test
processContextTests =
    describe "processContext"
        [ test "null context resets to empty" <|
            \_ ->
                let
                    ctx : ActiveContext
                    ctx =
                        { emptyCtx | vocabularyMapping = Just "http://schema.org/" }
                in
                Context.processContext ctx Encode.null
                    |> Expect.equal (Ok Context.emptyContext)
        , test "sets @vocab" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object [ ( "@vocab", Encode.string "http://schema.org/" ) ])
                    |> Result.map .vocabularyMapping
                    |> Expect.equal (Ok (Just "http://schema.org/"))
        , test "sets @base" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object [ ( "@base", Encode.string "http://example.org/" ) ])
                    |> Result.map .baseIri
                    |> Expect.equal (Ok (Just "http://example.org/"))
        , test "sets @language" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object [ ( "@language", Encode.string "EN" ) ])
                    |> Result.map .defaultLanguage
                    |> Expect.equal (Ok (Just "en"))
        , test "creates term definition from string" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object [ ( "name", Encode.string "http://schema.org/name" ) ])
                    |> Result.andThen
                        (\ctx ->
                            Context.getTermDefinition "name" ctx
                                |> Maybe.map .iriMapping
                                |> Result.fromMaybe "term not found"
                        )
                    |> Expect.equal (Ok "http://schema.org/name")
        , test "creates term definition from object with @id" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object
                        [ ( "name"
                          , Encode.object
                                [ ( "@id", Encode.string "http://schema.org/name" ) ]
                          )
                        ]
                    )
                    |> Result.andThen
                        (\ctx ->
                            Context.getTermDefinition "name" ctx
                                |> Maybe.map .iriMapping
                                |> Result.fromMaybe "term not found"
                        )
                    |> Expect.equal (Ok "http://schema.org/name")
        , test "creates term definition with @type mapping" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object
                        [ ( "homepage"
                          , Encode.object
                                [ ( "@id", Encode.string "http://schema.org/url" )
                                , ( "@type", Encode.string "@id" )
                                ]
                          )
                        ]
                    )
                    |> Result.andThen
                        (\ctx ->
                            Context.getTermDefinition "homepage" ctx
                                |> Maybe.map .typeMapping
                                |> Result.fromMaybe "term not found"
                        )
                    |> Expect.equal (Ok (Just "@id"))
        , test "creates term definition with @container" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.object
                        [ ( "items"
                          , Encode.object
                                [ ( "@id", Encode.string "http://example.org/items" )
                                , ( "@container", Encode.string "@list" )
                                ]
                          )
                        ]
                    )
                    |> Result.andThen
                        (\ctx ->
                            Context.getTermDefinition "items" ctx
                                |> Maybe.map .containerMapping
                                |> Result.fromMaybe "term not found"
                        )
                    |> Expect.equal (Ok [ "@list" ])
        , test "rejects remote context URL" <|
            \_ ->
                Context.processContext Context.emptyContext (Encode.string "http://schema.org/")
                    |> isErr
        , test "context array processes sequentially" <|
            \_ ->
                Context.processContext Context.emptyContext
                    (Encode.list identity
                        [ Encode.object [ ( "name", Encode.string "http://schema.org/name" ) ]
                        , Encode.object [ ( "@vocab", Encode.string "http://example.org/" ) ]
                        ]
                    )
                    |> Result.andThen
                        (\ctx ->
                            Context.getTermDefinition "name" ctx
                                |> Maybe.map .iriMapping
                                |> Result.fromMaybe "term not found"
                        )
                    |> Expect.equal (Ok "http://schema.org/name")
        ]



-- HELPERS


emptyCtx : ActiveContext
emptyCtx =
    Context.emptyContext


contextWithTerm : String -> String -> ActiveContext
contextWithTerm term iri =
    { emptyCtx
        | termDefinitions =
            Dict.singleton term
                { iriMapping = iri
                , reverse = False
                , typeMapping = Nothing
                , languageMapping = Nothing
                , containerMapping = []
                , protected = False
                , prefixFlag = False
                , scopedContext = Nothing
                }
    }


isErr : Result e a -> Expect.Expectation
isErr result =
    case result of
        Err _ ->
            Expect.pass

        Ok _ ->
            Expect.fail "Expected Err"
