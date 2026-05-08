module CipTest exposing (suite)

import Expect
import Json.Decode
import JsonLd
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "CIP test vectors"
        [ cip100Tests
        , cip136Tests
        ]



-- CIP-0100


cip100Tests : Test
cip100Tests =
    describe "CIP-0100"
        [ test "body canonicalization" <|
            \_ ->
                case Json.Decode.decodeString Json.Decode.value cip100BodyJson of
                    Err e ->
                        Expect.fail ("Invalid JSON input: " ++ Json.Decode.errorToString e)

                    Ok value ->
                        JsonLd.toCanonicalNQuads value
                            |> Expect.equal (Ok cip100BodyNq)
        ]


cip100BodyJson : String
cip100BodyJson =
    """{
    "@context": {
        "@language": "en-us",
        "hashAlgorithm": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#hashAlgorithm",
        "body": {
            "@id": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#body",
            "@context": {
                "references": {
                    "@id": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#references",
                    "@container": "@set",
                    "@context": {
                        "governanceMetadata": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#GovernanceMetadataReference",
                        "other": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#OtherReference",
                        "label": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-label",
                        "uri": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-uri"
                    }
                },
                "comment": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#comment",
                "externalUpdates": {
                    "@id": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#externalUpdates",
                    "@context": {
                        "title": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#update-title",
                        "uri": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#update-uri"
                    }
                }
            }
        },
        "authors": {
            "@id": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#authors",
            "@container": "@set",
            "@context": {
                "did": "@id",
                "name": "http://xmlns.com/foaf/0.1/name",
                "witness": {
                    "@id": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#witness",
                    "@context": {
                        "witnessAlgorithm": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#witnessAlgorithm",
                        "publicKey": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#publicKey",
                        "signature": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#signature"
                    }
                }
            }
        }
    },
    "body": {
      "references": [
        { "@type": "Other", "label": "CIP-100", "uri": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md" }
      ],
      "comment": "This is a test vector for CIP-100",
      "externalUpdates": [
        { "title": "Blog", "uri": "https://314pool.com" }
      ]
    }
  }"""


cip100BodyNq : String
cip100BodyNq =
    String.concat
        [ "_:c14n0 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#body> _:c14n2 .\n"
        , "_:c14n1 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-label> \"CIP-100\"@en-us .\n"
        , "_:c14n1 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-uri> \"https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md\"@en-us .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#comment> \"This is a test vector for CIP-100\"@en-us .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#externalUpdates> _:c14n3 .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#references> _:c14n1 .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#update-title> \"Blog\"@en-us .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#update-uri> \"https://314pool.com\"@en-us .\n"
        ]



-- CIP-0136


cip136Tests : Test
cip136Tests =
    describe "CIP-0136"
        [ test "treasury-withdrawal body canonicalization" <|
            \_ ->
                case Json.Decode.decodeString Json.Decode.value cip136TreasuryBodyJson of
                    Err e ->
                        Expect.fail ("Invalid JSON input: " ++ Json.Decode.errorToString e)

                    Ok value ->
                        JsonLd.toCanonicalNQuads value
                            |> Expect.equal (Ok cip136TreasuryBodyNq)
        , test "parameter-change body canonicalization" <|
            \_ ->
                case Json.Decode.decodeString Json.Decode.value cip136ParamChangeBodyJson of
                    Err e ->
                        Expect.fail ("Invalid JSON input: " ++ Json.Decode.errorToString e)

                    Ok value ->
                        JsonLd.toCanonicalNQuads value
                            |> Expect.equal (Ok cip136ParamChangeBodyNq)
        ]


cip136TreasuryBodyJson : String
cip136TreasuryBodyJson =
    """{
  "@context": {
    "@language": "en-us",
    "CIP100": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#",
    "CIP136": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#",
    "body": {
        "@id": "CIP136:body",
        "@context": {
            "references": {
                "@id": "CIP100:references",
                "@container": "@set",
                "@context": {
                    "GovernanceMetadata": "CIP100:GovernanceMetadataReference",
                    "Other": "CIP100:OtherReference",
                    "label": "CIP100:reference-label",
                    "uri": "CIP100:reference-uri",
                    "RelevantArticles": "CIP136:RelevantArticles"
                }
            },
            "summary": "CIP136:summary",
            "rationaleStatement": "CIP136:rationaleStatement",
            "precedentDiscussion": "CIP136:precedentDiscussion",
            "counterargumentDiscussion": "CIP136:counterargumentDiscussion",
            "conclusion": "CIP136:conclusion",
            "internalVote": {
                "@id": "CIP136:internalVote",
                "@container": "@set",
                "@context": {
                    "constitutional": "CIP136:constitutional",
                    "unconstitutional": "CIP136:unconstitutional",
                    "abstain": "CIP136:abstain",
                    "didNotVote": "CIP136:didNotVote",
                    "againstVote": "CIP136:againstVote"
                }
            }
        }
    }
  },
  "body": {
    "summary": "Ryan using treasury funds to buy an island is unconstitutional!",
    "rationaleStatement": "The Cardano treasury is not meant to be used for personal gain, it should be for the benefit of the community.",
    "precedentDiscussion": "No precedent",
    "counterargumentDiscussion": "It would be pretty cool.",
    "conclusion": "In conclusion spending the treasury to benefit a single dude, bad.",
    "internalVote": {
      "constitutional": 0,
      "unconstitutional": 1,
      "abstain": 0,
      "didNotVote": 0
    },
    "references": [
      {
        "@type": "relevantArticles",
        "label": "Article III section 8.",
        "uri": "https://github.com/IntersectMBO/interim-constitution/blob/main/cardano-constitution-0.txt#L231"
      },
      {
        "@type": "Other",
        "label": "A cool island for Ryan",
        "uri": "https://www.google.com/maps/place/World's+only+5th+order+recursive+island/@62.6511465,-97.7946829,15.75z/data=!4m14!1m7!3m6!1s0x5216a167810cee39:0x11431abdfe4c7421!2sWorld's+only+5th+order+recursive+island!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n!3m5!1s0x5216a167810cee39:0x11431abdfe4c7421!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n?authuser=0&entry=ttu"
      }
    ]
  }
}"""


cip136TreasuryBodyNq : String
cip136TreasuryBodyNq =
    String.concat
        [ "_:c14n0 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-label> \"Article III section 8.\"@en-us .\n"
        , "_:c14n0 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-uri> \"https://github.com/IntersectMBO/interim-constitution/blob/main/cardano-constitution-0.txt#L231\"@en-us .\n"
        , "_:c14n1 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#body> _:c14n4 .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#abstain> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#constitutional> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#didNotVote> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#unconstitutional> \"1\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n3 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#OtherReference> .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-label> \"A cool island for Ryan\"@en-us .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-uri> \"https://www.google.com/maps/place/World's+only+5th+order+recursive+island/@62.6511465,-97.7946829,15.75z/data=!4m14!1m7!3m6!1s0x5216a167810cee39:0x11431abdfe4c7421!2sWorld's+only+5th+order+recursive+island!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n!3m5!1s0x5216a167810cee39:0x11431abdfe4c7421!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n?authuser=0&entry=ttu\"@en-us .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#references> _:c14n0 .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#references> _:c14n3 .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#conclusion> \"In conclusion spending the treasury to benefit a single dude, bad.\"@en-us .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#counterargumentDiscussion> \"It would be pretty cool.\"@en-us .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#internalVote> _:c14n2 .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#precedentDiscussion> \"No precedent\"@en-us .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#rationaleStatement> \"The Cardano treasury is not meant to be used for personal gain, it should be for the benefit of the community.\"@en-us .\n"
        , "_:c14n4 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#summary> \"Ryan using treasury funds to buy an island is unconstitutional!\"@en-us .\n"
        ]


cip136ParamChangeBodyJson : String
cip136ParamChangeBodyJson =
    """{
  "@context": {
    "@language": "en-us",
    "CIP100": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#",
    "CIP136": "https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#",
    "body": {
        "@id": "CIP136:body",
        "@context": {
            "references": {
                "@id": "CIP100:references",
                "@container": "@set",
                "@context": {
                    "GovernanceMetadata": "CIP100:GovernanceMetadataReference",
                    "Other": "CIP100:OtherReference",
                    "label": "CIP100:reference-label",
                    "uri": "CIP100:reference-uri",
                    "RelevantArticles": "CIP136:RelevantArticles"
                }
            },
            "summary": "CIP136:summary",
            "rationaleStatement": "CIP136:rationaleStatement",
            "precedentDiscussion": "CIP136:precedentDiscussion",
            "counterargumentDiscussion": "CIP136:counterargumentDiscussion",
            "conclusion": "CIP136:conclusion",
            "internalVote": {
                "@id": "CIP136:internalVote",
                "@container": "@set",
                "@context": {
                    "constitutional": "CIP136:constitutional",
                    "unconstitutional": "CIP136:unconstitutional",
                    "abstain": "CIP136:abstain",
                    "didNotVote": "CIP136:didNotVote",
                    "againstVote": "CIP136:againstVote"
                }
            }
        }
    }
  },
  "body": {
    "summary": "We believing that the CC should abstain from voting on `committeeMaxTermLength` changes.",
    "rationaleStatement": "By changing the `committeeMaxTermLength` we are changing the maximum length of time that a committee member can serve. This is a change that should be made with caution, as it can affect the stability and continuity of the committee. Voting on `committeeMaxTermLength` would be a conflict of interest for us.",
    "internalVote": {
      "constitutional": 0,
      "unconstitutional": 0,
      "abstain": 1,
      "didNotVote": 0,
      "againstVote": 0
    },
    "references": [
      {
        "@type": "Other",
        "label": "A cool island for Ryan",
        "uri": "https://www.google.com/maps/place/World's+only+5th+order+recursive+island/@62.6511465,-97.7946829,15.75z/data=!4m14!1m7!3m6!1s0x5216a167810cee39:0x11431abdfe4c7421!2sWorld's+only+5th+order+recursive+island!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n!3m5!1s0x5216a167810cee39:0x11431abdfe4c7421!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n?authuser=0&entry=ttu"
      }
    ]
  }
}"""


cip136ParamChangeBodyNq : String
cip136ParamChangeBodyNq =
    String.concat
        [ "_:c14n0 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#body> _:c14n3 .\n"
        , "_:c14n1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#OtherReference> .\n"
        , "_:c14n1 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-label> \"A cool island for Ryan\"@en-us .\n"
        , "_:c14n1 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#reference-uri> \"https://www.google.com/maps/place/World's+only+5th+order+recursive+island/@62.6511465,-97.7946829,15.75z/data=!4m14!1m7!3m6!1s0x5216a167810cee39:0x11431abdfe4c7421!2sWorld's+only+5th+order+recursive+island!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n!3m5!1s0x5216a167810cee39:0x11431abdfe4c7421!8m2!3d62.651114!4d-97.7872244!16s%2Fg%2F11spwk2b6n?authuser=0&entry=ttu\"@en-us .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#abstain> \"1\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#againstVote> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#constitutional> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#didNotVote> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n2 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#unconstitutional> \"0\"^^<http://www.w3.org/2001/XMLSchema#integer> .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0100/README.md#references> _:c14n1 .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#internalVote> _:c14n2 .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#rationaleStatement> \"By changing the `committeeMaxTermLength` we are changing the maximum length of time that a committee member can serve. This is a change that should be made with caution, as it can affect the stability and continuity of the committee. Voting on `committeeMaxTermLength` would be a conflict of interest for us.\"@en-us .\n"
        , "_:c14n3 <https://github.com/cardano-foundation/CIPs/blob/master/CIP-0136/README.md#summary> \"We believing that the CC should abstain from voting on `committeeMaxTermLength` changes.\"@en-us .\n"
        ]
