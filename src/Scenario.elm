module Scenario exposing (Answer, Id(..), Kind(..), Result, Sample, Scenario, all, fixed, get, state, title)

{-| The decision page's scenarios: a set of typed questions for Clef and
five sample states to ask them about. Each scenario turns its typed answers
into `Answer`s the page can show side by side.
-}

import Ollama.Decision as Decision


type Id
    = Inbox
    | Community
    | Sales
    | Support


type alias Scenario =
    { tag : String
    , title : String
    , description : String
    , noun : String
    , samples : List Sample
    , questions : Decision.Questions Result
    , count : Int
    }


type alias Sample =
    { title : String
    , from : String
    , body : String
    }


{-| One sample's answers: a headline for the sample and each answer, in the
order the questions were asked.
-}
type alias Result =
    { summary : String
    , answers : List Answer
    }


{-| An answer as the page shows it: the picked option in a pill, a note on
how sure the model was, and a bar per option.
-}
type alias Answer =
    { question : String
    , kind : Kind
    , picked : String
    , note : String
    , bars : List ( String, Float )
    }


type Kind
    = Choice
    | Score
    | Noul


all : List Id
all =
    [ Inbox, Community, Sales, Support ]


get : Id -> Scenario
get id =
    case id of
        Inbox ->
            inbox

        Community ->
            community

        Sales ->
            sales

        Support ->
            support


{-| What Clef reads about a sample.
-}
state : Sample -> Decision.Content
state sample =
    Decision.Text ("From: " ++ sample.from ++ "\nSubject: " ++ sample.title ++ "\n\n" ++ sample.body)



-- SCENARIOS


inbox : Scenario
inbox =
    { tag = "Inbox"
    , title = "Email triage"
    , description = "Sort an inbox by category and priority, and spot which mails actually need a human reply."
    , noun = "emails"
    , count = 4
    , questions =
        Decision.questions
            (\category priority reply sentiment ->
                let
                    shown =
                        { category = choice "Category" category, priority = score "Priority" priority }
                in
                { summary = title shown.priority.picked ++ " · " ++ title shown.category.picked
                , answers = [ shown.category, shown.priority, noul "Needs reply" reply, score "Sentiment" sentiment ]
                }
            )
            |> Decision.ask "category"
                (Decision.choice (Decision.Text "What is this email about?")
                    (option "technical issue" "Something in the product is broken or blocking the sender")
                    (option "sales inquiry" "Interest in buying, pricing or a quote")
                    [ option "newsletter or spam" "Bulk mail, promotions or unsolicited offers"
                    , option "billing" "Invoices, charges or payment details"
                    , option "partnership" "A proposal to collaborate"
                    ]
                )
            |> Decision.ask "priority"
                (Decision.score (Decision.Text "How soon does this email need attention?") "low" "medium" [ "high", "urgent" ])
            |> Decision.ask "needs_reply"
                (Decision.noul (Decision.Text "Does this email need a personal reply from a human?") { false = Nothing, true = Nothing })
            |> Decision.ask "sentiment"
                (Decision.score (Decision.Text "How does the sender feel?") "upset" "neutral" [ "pleased" ])
    , samples =
        [ { title = "Payment failed twice"
          , from = "dana@brightloop.example"
          , body = "Hi, our card was declined twice this morning even though it works everywhere else. We have a client demo at 2pm and the workspace is now locked. Can someone unlock it right away? Happy to pay by invoice if that is faster."
          }
        , { title = "Guest post opportunity"
          , from = "outreach@rankrise.example"
          , body = "Hello! I love your blog and would like to contribute a high-quality guest post with a do-follow link. We offer very competitive rates. Let me know if you're interested!"
          }
        , { title = "Quote for 40 seats"
          , from = "marco@harborline.example"
          , body = "We're evaluating tools for our design team of 40 and would like a quote for annual billing, and whether SSO is included. We want to decide by the end of the month."
          }
        , { title = "Invoice #2291 looks wrong"
          , from = "accounts@kestrel.example"
          , body = "The March invoice charges us for 12 seats, but we downgraded to 8 in February. Could you send a corrected invoice?"
          }
        , { title = "Your weekly digest"
          , from = "digest@morningbrief.example"
          , body = "Here are this week's top stories: ten productivity hacks, the state of remote work, and more. Unsubscribe at any time."
          }
        ]
    }


community : Scenario
community =
    { tag = "Community"
    , title = "Comment moderation"
    , description = "Approve, flag or remove user comments and tag each one with a calibrated sentiment level."
    , noun = "comments"
    , count = 4
    , questions =
        Decision.questions
            (\action sentiment spam attack ->
                let
                    shown =
                        { action = choice "Action" action, sentiment = score "Sentiment" sentiment }
                in
                { summary = title shown.action.picked ++ " · " ++ title shown.sentiment.picked
                , answers = [ shown.action, shown.sentiment, noul "Spam" spam, noul "Personal attack" attack ]
                }
            )
            |> Decision.ask "action"
                (Decision.choice (Decision.Text "What should a moderator do with this comment?")
                    (option "approve" "Fine to publish as it is")
                    (option "flag" "Needs a human moderator to look at it")
                    [ option "remove" "Spam, abuse or otherwise against the rules" ]
                )
            |> Decision.ask "sentiment"
                (Decision.score (Decision.Text "How does the commenter feel about the post?") "very negative" "negative" [ "neutral", "positive", "very positive" ])
            |> Decision.ask "spam"
                (Decision.noul (Decision.Text "Is this comment spam or self-promotion?") { false = Nothing, true = Nothing })
            |> Decision.ask "attack"
                (Decision.noul (Decision.Text "Does the comment insult or attack a person?") { false = Nothing, true = Nothing })
    , samples =
        [ { title = "Finally fixed my sync problem"
          , from = "@lena_codes"
          , body = "This walkthrough finally fixed the sync issue I've had for weeks. The screenshots made it really easy to follow, thank you!"
          }
        , { title = "Followers fast"
          , from = "@growth_hax99"
          , body = "Want 10k followers fast?? Visit my profile for the best deals, 100% real accounts!!!"
          }
        , { title = "Not convinced"
          , from = "@tomasz"
          , body = "I don't really agree that the new layout is better. The old sidebar was faster to navigate; honestly it feels like a step back."
          }
        , { title = "Worst update ever"
          , from = "@anon4821"
          , body = "Whoever wrote this is an idiot and should be fired. Worst update ever."
          }
        , { title = "Export to CSV?"
          , from = "@priya.k"
          , body = "Does this also work for exporting to CSV, or only PDF? I couldn't find it in the docs."
          }
        ]
    }


sales : Scenario
sales =
    { tag = "Sales"
    , title = "Lead scoring"
    , description = "Turn inbound messages into a 0 to 100 lead score from intent, budget, authority and company size."
    , noun = "messages"
    , count = 4
    , questions =
        Decision.questions
            (\intent budget authority size ->
                let
                    shown =
                        { intent = score "Intent" intent
                        , budget = score "Budget" budget
                        , size = choice "Company size" size
                        }

                    -- Each answer as 0 to 1, with authority and intent weighing most.
                    lead =
                        0.35 * scale intent + 0.25 * scale budget + 0.25 * authority + 0.15 * expected size.probabilities
                in
                { summary = String.fromInt (round (100 * lead)) ++ " / 100 · " ++ title shown.size.picked
                , answers = [ shown.intent, shown.budget, noul "Decision maker" authority, shown.size ]
                }
            )
            |> Decision.ask "intent"
                (Decision.score (Decision.Text "How ready is the sender to buy?") "none" "low" [ "medium", "high" ])
            |> Decision.ask "budget"
                (Decision.score (Decision.Text "How much budget does the sender have for this?") "none mentioned" "small" [ "medium", "large" ])
            |> Decision.ask "authority"
                (Decision.noul (Decision.Text "Can the sender make or sign off on the purchase?") { false = Nothing, true = Nothing })
            |> Decision.ask "size"
                (Decision.choice (Decision.Text "How big is the sender's organisation?")
                    (option "individual" "One person, a student or a hobbyist")
                    (option "small team" "Up to about 50 people")
                    [ option "mid-market" "About 50 to 1,000 people"
                    , option "enterprise" "More than 1,000 people"
                    ]
                )
    , samples =
        [ { title = "Rollout for 2,000 staff"
          , from = "cio@meridianhealth.example"
          , body = "I'm the CIO at a hospital group with 2,000 staff. We have budget approved this quarter and want to roll out a scheduling tool across all sites. Can we book a demo next week?"
          }
        , { title = "Student project"
          , from = "sam.lee@campus.example"
          , body = "Hi, I'm a student working on a class project. Is there a free plan I could use for a few months?"
          }
        , { title = "Pricing for our agency"
          , from = "hello@northwind.example"
          , body = "We're a 15-person agency. What would pricing look like for the team plan? Our ops lead will make the call."
          }
        , { title = "Just browsing"
          , from = "j.ortiz@mail.example"
          , body = "Saw your ad, looks cool. Not looking to buy anything right now, just curious what it does."
          }
        , { title = "Replacing our vendor"
          , from = "procurement@atlaslogistics.example"
          , body = "Our contract with our current vendor ends in 60 days. I head procurement for a 600-person logistics company and we have roughly $80k allocated. Please send security docs and a proposal."
          }
        ]
    }


support : Scenario
support =
    { tag = "Support"
    , title = "Support ticket routing"
    , description = "Send each ticket to the right team with an urgency level and an early warning for churn risk."
    , noun = "tickets"
    , count = 4
    , questions =
        Decision.questions
            (\team urgency churn refund ->
                let
                    shown =
                        { team = choice "Team" team, urgency = score "Urgency" urgency }
                in
                { summary =
                    title shown.urgency.picked
                        ++ " · "
                        ++ title shown.team.picked
                        ++ (if churn >= 0.5 then
                                " · Churn risk"

                            else
                                ""
                           )
                , answers = [ shown.team, shown.urgency, noul "Churn risk" churn, noul "Refund requested" refund ]
                }
            )
            |> Decision.ask "team"
                (Decision.choice (Decision.Text "Which team should handle this ticket?")
                    (option "billing" "Charges, refunds, invoices and plans")
                    (option "technical" "Bugs, errors, outages and performance")
                    [ option "account" "Logins, members, permissions and settings"
                    , option "sales" "Upgrades, new seats and contracts"
                    ]
                )
            |> Decision.ask "urgency"
                (Decision.score (Decision.Text "How urgent is this ticket?") "low" "normal" [ "high", "critical" ])
            |> Decision.ask "churn"
                (Decision.noul (Decision.Text "Is the customer at risk of leaving?") { false = Nothing, true = Nothing })
            |> Decision.ask "refund"
                (Decision.noul (Decision.Text "Is the customer asking for money back?") { false = Nothing, true = Nothing })
    , samples =
        [ { title = "Can't log in after reset"
          , from = "noah@fieldnote.example"
          , body = "I reset my password twice and still get 'invalid credentials'. My whole team is blocked and we have a launch today."
          }
        , { title = "Charged after cancelling"
          , from = "ruth.m@mail.example"
          , body = "I cancelled last month but was charged again. This is the second time. If it isn't refunded I'm moving to another provider."
          }
        , { title = "Add a teammate"
          , from = "ops@quietpine.example"
          , body = "How do I add a new teammate to our workspace? I couldn't find the invite button."
          }
        , { title = "Export keeps timing out"
          , from = "data@larkspur.example"
          , body = "Exporting our project history times out after a minute. We need the data for an audit on Friday."
          }
        , { title = "Switch to annual?"
          , from = "finance@bluefern.example"
          , body = "We'd like to switch to annual billing and add 10 seats. Who can help with that?"
          }
        ]
    }



-- ANSWERS


{-| An option whose wire key is its label in snake case.
-}
option : String -> String -> ( String, String, Maybe String )
option label description =
    ( label, String.replace " " "_" (String.replace "-" "_" label), Just description )


choice : String -> Decision.Choice String -> Answer
choice question answer =
    { question = question
    , kind = Choice
    , picked = answer.choice
    , note = "confidence " ++ percent answer.confidence
    , bars = answer.probabilities
    }


{-| The picked level is the one nearest the probability-weighted score.
-}
score : String -> Decision.Score -> Answer
score question answer =
    { question = question
    , kind = Score
    , picked =
        List.drop (round answer.score) answer.probabilities
            |> List.head
            |> Maybe.map Tuple.first
            |> Maybe.withDefault ""
    , note = "score " ++ fixed answer.score ++ " / " ++ String.fromInt (List.length answer.probabilities - 1)
    , bars = answer.probabilities
    }


noul : String -> Float -> Answer
noul question yes =
    { question = question
    , kind = Noul
    , picked =
        if yes >= 0.5 then
            "yes"

        else
            "no"
    , note = "p(yes) " ++ percent yes
    , bars = [ ( "yes", yes ), ( "no", 1 - yes ) ]
    }


{-| A score from 0 to 1.
-}
scale : Decision.Score -> Float
scale answer =
    answer.score / toFloat (max 1 (List.length answer.probabilities - 1))


{-| The expected option position from 0 to 1, for options listed in order.
-}
expected : List ( a, Float ) -> Float
expected probabilities =
    List.indexedMap (\index ( _, p ) -> toFloat index * p) probabilities
        |> List.sum
        |> (\sum -> sum / toFloat (max 1 (List.length probabilities - 1)))


title : String -> String
title text =
    String.words text
        |> List.map (\word -> String.toUpper (String.left 1 word) ++ String.dropLeft 1 word)
        |> String.join " "


percent : Float -> String
percent p =
    String.fromInt (round (100 * p)) ++ "%"


fixed : Float -> String
fixed x =
    let
        hundredths =
            round (100 * x)
    in
    String.fromInt (hundredths // 100) ++ "." ++ String.padLeft 2 '0' (String.fromInt (modBy 100 hundredths))
