module Shared.GuessOut exposing
    ( GuessOut, init, isEmpty
    , Ball, currentMillis, progress
    , tick, add, makeGuess
    , animationTick
    , view
    )

{-|

@docs GuessOut, init, isEmpty

@docs Ball, currentMillis, remainingMillis, progress

@docs tick, add, makeGuess

@docs animationTick

@docs view

-}

import Browser.Events as E
import Html as H exposing (Attribute, Html)
import Html.Attributes as A
import Time exposing (Posix)



-- MODEL


type alias GuessOut =
    { now : Posix
    , balls : List Ball
    }


init : GuessOut
init =
    { now = Time.millisToPosix 0
    , balls = []
    }


isEmpty : GuessOut -> Bool
isEmpty =
    List.isEmpty << .balls


type alias Ball =
    { startMillis : Int
    , totalMillis : Int
    }


currentMillis : GuessOut -> Ball -> Int
currentMillis { now } { startMillis } =
    Time.posixToMillis now - startMillis


progress : GuessOut -> Ball -> Float
progress model ball =
    clamp 0 1 (toFloat (currentMillis model ball) / toFloat ball.totalMillis)



-- UPDATE


tick : Posix -> GuessOut -> GuessOut
tick now model =
    { model | now = now }


add : Ball -> GuessOut -> GuessOut
add ball model =
    { model | balls = ball :: model.balls }


makeGuess : GuessOut -> Maybe ( Ball, GuessOut )
makeGuess model =
    case List.sortBy (progress model >> negate) model.balls of
        [] ->
            Nothing

        ball :: balls ->
            Just ( ball, { model | balls = balls } )



-- SUBSCRIPTIONS


animationTick : (Posix -> msg) -> GuessOut -> Sub msg
animationTick toMsg model =
    if isEmpty model then
        Sub.none

    else
        E.onAnimationFrame toMsg



-- VIEW


view : GuessOut -> List (Attribute msg) -> Html msg
view model attributes =
    let
        viewBall : Ball -> Html msg
        viewBall ball =
            let
                progressPercent : String
                progressPercent =
                    String.fromFloat (progress model ball * 100) ++ "%"
            in
            H.div
                [ A.class "ball"
                , A.attribute "style" ("--ball-progress: " ++ progressPercent)
                ]
                []
    in
    H.div (A.class "guess-out" :: attributes)
        [ H.div
            [ A.class "ball-track" ]
            (List.map viewBall model.balls)
        ]
