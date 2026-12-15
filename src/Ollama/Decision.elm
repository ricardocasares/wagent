module Ollama.Decision exposing
    ( Request, Content(..), KeepAlive(..)
    , Questions, questions, ask
    , Question, choice, noul, score
    , Response, Choice, Score, Usage
    , send, encode, decoder
    )

{-| System One decisions (`POST /v1/systemone`): ask a decision model (Nimble,
Tev, Clef, Clef Flash) typed questions about a state and get one answer per
question, in a single non-streamed response.

Questions are built like a JSON decoder pipeline, so each answer lands in a
field of the caller's own record with the type its question implies: a `noul`
answers a `Float`, a `choice` a `Choice` of the caller's option type, a `score`
a `Score`.

    type Team
        = Billing
        | Technical

    type alias Ticket =
        { refund : Float, team : Decision.Choice Team, urgency : Decision.Score }

    Decision.send Client.local
        { model = "nimble"
        , state = Decision.Text ticket
        , questions =
            Decision.questions Ticket
                |> Decision.ask "refund"
                    (Decision.noul (Decision.Text "Is a refund being requested?")
                        { false = Nothing, true = Nothing }
                    )
                |> Decision.ask "team"
                    (Decision.choice (Decision.Text "Which team should handle this?")
                        ( Billing, "billing", Just "Payments and refunds" )
                        ( Technical, "technical", Just "Software problems" )
                        []
                    )
                |> Decision.ask "urgency"
                    (Decision.score (Decision.Text "How urgent is this?") "Routine" "Soon" [ "Immediate" ])
        , images = []
        , keepAlive = Nothing
        }
        GotTicket

Then `response.answers.urgency.score` is the urgency, from 0 to 2.

-}

import Base64
import Bytes
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client


{-| `images` are PNG, JPEG or WebP files (or WAV clips, for models with audio
input), shared by every question, for models that read them (Clef).
-}
type alias Request a =
    { model : String
    , state : Content
    , questions : Questions a
    , images : List Bytes.Bytes
    , keepAlive : Maybe KeepAlive
    }


{-| A state or a question's instructions: nonblank text, or a JSON object or
array the server serializes as JSON text. A question's instructions can refer
to the state's fields in backticks.
-}
type Content
    = Text String
    | Object (List ( String, Encode.Value ))
    | Array (List Encode.Value)


{-| How long the model stays loaded after the request (the server's default,
5 minutes unless configured, when `Nothing`). `Seconds` is positive: zero is
`Unload`, a negative number `Forever`.
-}
type KeepAlive
    = Seconds Int
    | Forever
    | Unload



-- QUESTIONS


{-| Named questions whose answers decode into an `a`. Build them with
`questions` and `ask`, like a decoder pipeline.
-}
type Questions a
    = Questions (List ( String, Encode.Value )) (Decode.Decoder a)


{-| One question, whose answer is an `answer`. The constructors take exactly
the criteria of their type.
-}
type Question answer
    = Question
        { instructions : Content
        , criteria : Criteria
        , decoder : Decode.Decoder answer
        }


type Criteria
    = Options (List ( String, Maybe String ))
    | Outcomes { false : Maybe String, true : Maybe String }
    | Levels (List String)


{-| Start a pipeline with the function that receives the answers, in the order
they are asked.
-}
questions : a -> Questions a
questions toAnswers =
    Questions [] (Decode.succeed toAnswers)


{-| Ask a question under a name. Asking two questions under the same name fails
the response's decoding, since the server would only answer one of them.
-}
ask : String -> Question answer -> Questions (answer -> a) -> Questions a
ask name (Question question) (Questions fields toAnswers) =
    Questions (fields ++ [ ( name, encodeQuestion question ) ])
        (if List.any (Tuple.first >> (==) name) fields then
            Decode.fail ("the question " ++ name ++ " is asked twice")

         else
            Decode.map2 (|>) (Decode.field name (answer (kind question.criteria) question.decoder)) toAnswers
        )


{-| Pick one of at least two options, each given as the value it answers, its
key on the wire and an optional description. Keys must be distinct and
nonblank. A local server takes up to 26 options, the cloud up to 255; more get
a 400 before the model runs.
-}
choice : Content -> ( a, String, Maybe String ) -> ( a, String, Maybe String ) -> List ( a, String, Maybe String ) -> Question (Choice a)
choice instructions first second rest =
    let
        options =
            first :: second :: rest

        option key =
            case List.filter (\( _, k, _ ) -> k == key) options of
                ( value, _, _ ) :: _ ->
                    Decode.succeed value

                [] ->
                    Decode.fail ("unknown option " ++ key)
    in
    Question
        { instructions = instructions
        , criteria = Options (List.map (\( _, key, description ) -> ( key, description )) options)
        , decoder =
            Decode.map3 Choice
                (Decode.field "choice" (Decode.string |> Decode.andThen option))
                (Decode.field "probabilities"
                    (all (List.map (\( value, key, _ ) -> Decode.map (Tuple.pair value) (Decode.field key Decode.float)) options))
                )
                (Decode.field "confidence" Decode.float)
        }


{-| A yes/no question, answered with the probability of `true` (from 0 to 1).
Outcomes without a description use the model's defaults.
-}
noul : Content -> { false : Maybe String, true : Maybe String } -> Question Float
noul instructions outcomes =
    Question
        { instructions = instructions
        , criteria = Outcomes outcomes
        , decoder = Decode.field "noul" Decode.float
        }


{-| Score on a scale of at least two levels, from the lowest to the highest,
and at most ten (more get a 400 before the model runs).
-}
score : Content -> String -> String -> List String -> Question Score
score instructions lowest next higher =
    let
        levels =
            lowest :: next :: higher
    in
    Question
        { instructions = instructions
        , criteria = Levels levels
        , decoder =
            Decode.map3 Score
                (Decode.field "score" Decode.float)
                (Decode.field "probabilities"
                    (all (List.indexedMap (\index level -> Decode.map (Tuple.pair level) (Decode.field (String.fromInt index) Decode.float)) levels))
                )
                (Decode.field "confidence" Decode.float)
        }



-- RESPONSE


type alias Response a =
    { model : String
    , answers : a
    , usage : Usage
    }


{-| The likeliest option, and every option's probability in the order they
were given. `confidence` (0 to 1) is how strongly one option dominates, not how
likely it is to be right.
-}
type alias Choice a =
    { choice : a
    , probabilities : List ( a, Float )
    , confidence : Float
    }


{-| `score` is the probability-weighted average of the zero-based levels, from
0 to the number of levels minus 1. `probabilities` pairs each level, lowest
first, with its probability.
-}
type alias Score =
    { score : Float
    , probabilities : List ( String, Float )
    , confidence : Float
    }


{-| Tokens the model evaluated (`input`) and generated internally to score
(`output`), not the length of the response.
-}
type alias Usage =
    { input : Int
    , output : Int
    }



-- HTTP


send : Client.Config -> Request a -> (Result Client.Error (Response a) -> msg) -> Cmd msg
send config request toMsg =
    Client.post config
        "/v1/systemone"
        (Http.jsonBody (encode request))
        (Client.expectJson toMsg (decoder request.questions))


encode : Request a -> Encode.Value
encode request =
    let
        (Questions fields _) =
            request.questions
    in
    Encode.object
        (List.concat
            [ [ ( "model", Encode.string request.model )
              , ( "state", encodeContent request.state )
              ]
            , if List.isEmpty request.images then
                []

              else
                [ ( "images", Encode.list (Base64.fromBytes >> Encode.string) request.images ) ]
            , [ ( "questions", Encode.object fields ) ]
            , case request.keepAlive of
                Just keepAlive ->
                    [ ( "keep_alive", encodeKeepAlive keepAlive ) ]

                Nothing ->
                    []
            ]
        )


decoder : Questions a -> Decode.Decoder (Response a)
decoder (Questions _ answers) =
    Decode.map3 Response
        (Decode.field "model" Decode.string)
        (Decode.field "answers" answers)
        (Decode.field "usage"
            (Decode.map2 Usage
                (Decode.field "input_tokens" Decode.int)
                (Decode.field "output_tokens" Decode.int)
            )
        )



-- INTERNAL


encodeQuestion : { instructions : Content, criteria : Criteria, decoder : Decode.Decoder answer } -> Encode.Value
encodeQuestion question =
    Encode.object
        (( "type", Encode.string (kind question.criteria) )
            :: ( "instructions", encodeContent question.instructions )
            :: encodeCriteria question.criteria
        )


encodeCriteria : Criteria -> List ( String, Encode.Value )
encodeCriteria criteria =
    case criteria of
        Options options ->
            [ ( "criteria"
              , Encode.object (List.map (Tuple.mapSecond (Maybe.map Encode.string >> Maybe.withDefault Encode.null)) options)
              )
            ]

        Outcomes outcomes ->
            case List.filterMap (\( key, description ) -> Maybe.map (Encode.string >> Tuple.pair key) description) [ ( "false", outcomes.false ), ( "true", outcomes.true ) ] of
                [] ->
                    []

                described ->
                    [ ( "criteria", Encode.object described ) ]

        Levels levels ->
            [ ( "criteria", Encode.list Encode.string levels ) ]


kind : Criteria -> String
kind criteria =
    case criteria of
        Options _ ->
            "choice"

        Outcomes _ ->
            "noul"

        Levels _ ->
            "score"


{-| An answer's fields, once its `type` matches the question's.
-}
answer : String -> Decode.Decoder a -> Decode.Decoder a
answer expected fields =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\actual ->
                if actual == expected then
                    fields

                else
                    Decode.fail ("expected a " ++ expected ++ " answer, got " ++ actual)
            )


all : List (Decode.Decoder a) -> Decode.Decoder (List a)
all =
    List.foldr (Decode.map2 (::)) (Decode.succeed [])


encodeContent : Content -> Encode.Value
encodeContent content =
    case content of
        Text text ->
            Encode.string text

        Object fields ->
            Encode.object fields

        Array items ->
            Encode.list identity items


encodeKeepAlive : KeepAlive -> Encode.Value
encodeKeepAlive keepAlive =
    case keepAlive of
        Seconds seconds ->
            Encode.int seconds

        Forever ->
            Encode.int -1

        Unload ->
            Encode.int 0
