module Ollama.DecisionTest exposing (suite)

import Base64
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Decision as Decision
import Test


type Label
    = Billing
    | Bug
    | Account


type App
    = Vscode
    | Terminal
    | Browser
    | Other


labelQuestions : Decision.Questions (Decision.Choice Label)
labelQuestions =
    Decision.questions identity
        |> Decision.ask "label"
            (Decision.choice (Decision.Text "Which label fits this ticket?")
                ( Billing, "billing", Just "Payments and refunds" )
                ( Bug, "bug", Just "Software errors" )
                [ ( Account, "account", Just "Login and account access" ) ]
            )


screenshotQuestions : Decision.Questions { hasOllama : Float, app : Decision.Choice App }
screenshotQuestions =
    Decision.questions (\hasOllama app -> { hasOllama = hasOllama, app = app })
        |> Decision.ask "has_ollama"
            (Decision.noul (Decision.Text "Does this image contain Ollama?") { false = Nothing, true = Nothing })
        |> Decision.ask "app"
            (Decision.choice (Decision.Text "Which application is shown in this screenshot?")
                ( Vscode, "vscode", Just "Visual Studio Code" )
                ( Terminal, "terminal", Just "A terminal emulator" )
                [ ( Browser, "browser", Just "A web browser" )
                , ( Other, "other", Just "A different application" )
                ]
            )


ticketQuestions : Decision.Questions { refund : Float, urgency : Decision.Score }
ticketQuestions =
    Decision.questions (\refund urgency -> { refund = refund, urgency = urgency })
        |> Decision.ask "refund"
            (Decision.noul (Decision.Text "Is the customer requesting a refund?")
                { false = Just "No refund is requested", true = Just "The customer requests a refund" }
            )
        |> Decision.ask "urgency"
            (Decision.score (Decision.Text "How urgently does this ticket need a response?")
                "Routine: no time pressure"
                "Soon: a customer is inconvenienced"
                [ "Immediate: a critical service is unavailable" ]
            )


{-| Compare JSON by content, whatever its whitespace.
-}
expectJson : String -> Encode.Value -> Expect.Expectation
expectJson expected actual =
    Decode.decodeString Decode.value expected
        |> Result.map (Encode.encode 0)
        |> Expect.equal (Ok (Encode.encode 0 actual))


suite : Test.Test
suite =
    Test.describe "Ollama.Decision"
        [ Test.test "encodes the choice example" <|
            \() ->
                Decision.encode
                    { model = "nimble"
                    , state = Decision.Text "Our checkout has returned 500 errors since 9am."
                    , questions = labelQuestions
                    , images = []
                    , keepAlive = Nothing
                    }
                    |> expectJson """{
    "model": "nimble",
    "state": "Our checkout has returned 500 errors since 9am.",
    "questions": {
      "label": {
        "type": "choice",
        "instructions": "Which label fits this ticket?",
        "criteria": {
          "billing": "Payments and refunds",
          "bug": "Software errors",
          "account": "Login and account access"
        }
      }
    }
  }"""
        , Test.test "decodes the choice example" <|
            \() ->
                Decode.decodeString (Decision.decoder labelQuestions) """{
  "model": "nimble",
  "answers": {
    "label": {
      "type": "choice",
      "choice": "bug",
      "probabilities": {"billing": 0.0125, "bug": 0.9781, "account": 0.0093},
      "confidence": 0.8906
    }
  },
  "usage": {"input_tokens": 174, "output_tokens": 1}
}"""
                    |> Expect.equal
                        (Ok
                            { model = "nimble"
                            , answers =
                                { choice = Bug
                                , probabilities = [ ( Billing, 0.0125 ), ( Bug, 0.9781 ), ( Account, 0.0093 ) ]
                                , confidence = 0.8906
                                }
                            , usage = { input = 174, output = 1 }
                            }
                        )
        , Test.test "encodes the image example, with a PNG signature for the image" <|
            \() ->
                case Base64.toBytes "iVBORw0KGgo=" of
                    Just image ->
                        Decision.encode
                            { model = "clef-flash"
                            , state = Decision.Text "A user took this screenshot and wants to know what it shows."
                            , questions = screenshotQuestions
                            , images = [ image ]
                            , keepAlive = Nothing
                            }
                            |> expectJson """{
    "model": "clef-flash",
    "state": "A user took this screenshot and wants to know what it shows.",
    "images": ["iVBORw0KGgo="],
    "questions": {
      "has_ollama": {
        "type": "noul",
        "instructions": "Does this image contain Ollama?"
      },
      "app": {
        "type": "choice",
        "instructions": "Which application is shown in this screenshot?",
        "criteria": {
          "vscode": "Visual Studio Code",
          "terminal": "A terminal emulator",
          "browser": "A web browser",
          "other": "A different application"
        }
      }
    }
  }"""

                    Nothing ->
                        Expect.fail "bad base64"
        , Test.test "decodes the image example, keeping the options in request order" <|
            \() ->
                Decode.decodeString (Decision.decoder screenshotQuestions) """{
  "model": "clef-flash",
  "answers": {
    "has_ollama": {"type": "noul", "noul": 0.959},
    "app": {
      "type": "choice",
      "choice": "vscode",
      "probabilities": {"vscode": 0.966, "other": 0.017, "browser": 0.010, "terminal": 0.007},
      "confidence": 0.868
    }
  },
  "usage": {"input_tokens": 677, "output_tokens": 0}
}"""
                    |> Expect.equal
                        (Ok
                            { model = "clef-flash"
                            , answers =
                                { hasOllama = 0.959
                                , app =
                                    { choice = Vscode
                                    , probabilities = [ ( Vscode, 0.966 ), ( Terminal, 0.007 ), ( Browser, 0.01 ), ( Other, 0.017 ) ]
                                    , confidence = 0.868
                                    }
                                }
                            , usage = { input = 677, output = 0 }
                            }
                        )
        , Test.test "encodes the multiple-questions example, with a JSON state" <|
            \() ->
                Decision.encode
                    { model = "nimble"
                    , state = Decision.Object [ ( "ticket", Encode.string "I was charged twice. Please refund the extra payment." ) ]
                    , questions = ticketQuestions
                    , images = []
                    , keepAlive = Nothing
                    }
                    |> expectJson """{
    "model": "nimble",
    "state": {"ticket": "I was charged twice. Please refund the extra payment."},
    "questions": {
      "refund": {
        "type": "noul",
        "instructions": "Is the customer requesting a refund?",
        "criteria": {
          "false": "No refund is requested",
          "true": "The customer requests a refund"
        }
      },
      "urgency": {
        "type": "score",
        "instructions": "How urgently does this ticket need a response?",
        "criteria": [
          "Routine: no time pressure",
          "Soon: a customer is inconvenienced",
          "Immediate: a critical service is unavailable"
        ]
      }
    }
  }"""
        , Test.test "decodes a score answer (the doc gives only the refund 0.9989 and urgency 0.8308)" <|
            \() ->
                Decode.decodeString (Decision.decoder ticketQuestions) """{
  "model": "nimble",
  "answers": {
    "refund": {"type": "noul", "noul": 0.9989},
    "urgency": {
      "type": "score",
      "score": 0.8308,
      "legend": {"0": "Routine: no time pressure", "1": "Soon: a customer is inconvenienced", "2": "Immediate: a critical service is unavailable"},
      "probabilities": {"0": 0.2546, "1": 0.66, "2": 0.0854},
      "confidence": 0.2421
    }
  },
  "usage": {"input_tokens": 210, "output_tokens": 2}
}"""
                    |> Expect.equal
                        (Ok
                            { model = "nimble"
                            , answers =
                                { refund = 0.9989
                                , urgency =
                                    { score = 0.8308
                                    , probabilities =
                                        [ ( "Routine: no time pressure", 0.2546 )
                                        , ( "Soon: a customer is inconvenienced", 0.66 )
                                        , ( "Immediate: a critical service is unavailable", 0.0854 )
                                        ]
                                    , confidence = 0.2421
                                    }
                                }
                            , usage = { input = 210, output = 2 }
                            }
                        )
        , Test.test "encodes the cloud example, and a keep-alive" <|
            \() ->
                Decision.encode
                    { model = "clef:cloud"
                    , state = Decision.Text "Our checkout has returned 500 errors since 9am."
                    , questions =
                        Decision.questions identity
                            |> Decision.ask "urgent"
                                (Decision.noul (Decision.Text "Does this ticket need attention within the hour?") { false = Nothing, true = Nothing })
                    , images = []
                    , keepAlive = Just Decision.Forever
                    }
                    |> expectJson """{
    "model": "clef:cloud",
    "state": "Our checkout has returned 500 errors since 9am.",
    "questions": {
      "urgent": {
        "type": "noul",
        "instructions": "Does this ticket need attention within the hour?"
      }
    },
    "keep_alive": -1
  }"""
        , Test.test "encodes an option without a description as null" <|
            \() ->
                Decision.encode
                    { model = "nimble"
                    , state = Decision.Array [ Encode.string "a", Encode.string "b" ]
                    , questions =
                        Decision.questions identity
                            |> Decision.ask "q" (Decision.choice (Decision.Text "Which?") ( True, "yes", Nothing ) ( False, "no", Just "Not at all" ) [])
                    , images = []
                    , keepAlive = Just (Decision.Seconds 300)
                    }
                    |> expectJson """{"model":"nimble","state":["a","b"],"questions":{"q":{"type":"choice","instructions":"Which?","criteria":{"yes":null,"no":"Not at all"}}},"keep_alive":300}"""
        , Test.test "rejects an answer of another type" <|
            \() ->
                Decode.decodeString (Decision.decoder labelQuestions)
                    """{"model":"nimble","answers":{"label":{"type":"noul","noul":0.5}},"usage":{"input_tokens":1,"output_tokens":1}}"""
                    |> Expect.err
        , Test.test "rejects a choice that is not an option" <|
            \() ->
                Decode.decodeString (Decision.decoder labelQuestions)
                    """{"model":"nimble","answers":{"label":{"type":"choice","choice":"sales","probabilities":{"billing":0.3,"bug":0.3,"account":0.4},"confidence":0.1}},"usage":{"input_tokens":1,"output_tokens":1}}"""
                    |> Expect.err
        , Test.test "rejects a missing answer" <|
            \() ->
                Decode.decodeString (Decision.decoder screenshotQuestions)
                    """{"model":"clef-flash","answers":{"has_ollama":{"type":"noul","noul":0.9}},"usage":{"input_tokens":1,"output_tokens":0}}"""
                    |> Expect.err
        , Test.test "fails a response to a question asked twice under one name" <|
            \() ->
                Decode.decodeString
                    (Decision.decoder
                        (Decision.questions Tuple.pair
                            |> Decision.ask "q" (Decision.noul (Decision.Text "One?") { false = Nothing, true = Nothing })
                            |> Decision.ask "q" (Decision.noul (Decision.Text "Two?") { false = Nothing, true = Nothing })
                        )
                    )
                    """{"model":"nimble","answers":{"q":{"type":"noul","noul":0.5}},"usage":{"input_tokens":1,"output_tokens":1}}"""
                    |> Expect.err
        , Test.test "reads the error for a model that is not pulled (live 404)" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":"model 'nimble' not found"}"""
                    |> Expect.equal (Ok "model 'nimble' not found")
        ]
