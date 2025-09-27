module Demo exposing (main)

import Browser exposing (Document)
import Browser.Events as BE
import Html as H exposing (Html)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Random exposing (Seed)
import Shared.GuessOut as GuessOut exposing (Ball, GuessOut)
import Shared.Theme as Theme exposing (Theme)
import Task
import Time exposing (Posix)



-- MAIN


type alias Flags =
    {}


main : Program Flags Model Msg
main =
    Browser.document
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }



-- MODEL


type alias Model =
    { seed : Seed
    , themes : List Theme
    , guessOut : GuessOut
    , latestResult : Maybe Int
    }


init : Flags -> ( Model, Cmd Msg )
init _ =
    ( { seed = Random.initialSeed 0
      , themes = Theme.list
      , guessOut = GuessOut.init
      , latestResult = Nothing
      }
    , Random.generate Seed Random.independentSeed
    )



-- UPDATE


type Msg
    = Seed Seed
    | Tick Posix
    | NextTheme
    | InvertTheme
    | RequestBall
    | Add Ball
    | MakeGuess


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Seed seed ->
            ( { model | seed = seed }, Cmd.none )

        Tick now ->
            let
                guessOut =
                    GuessOut.tick now model.guessOut
            in
            ( { model | guessOut = guessOut }, Cmd.none )

        NextTheme ->
            let
                themes =
                    List.drop 1 model.themes ++ List.take 1 model.themes
            in
            ( { model | themes = themes }, Cmd.none )

        InvertTheme ->
            let
                themes =
                    List.map Theme.invert model.themes
            in
            ( { model | themes = themes }, Cmd.none )

        RequestBall ->
            let
                ( totalMillis, seed ) =
                    Random.step (Random.int 2500 4500) model.seed

                addBall now =
                    Add
                        { startMillis = Time.posixToMillis now
                        , totalMillis = totalMillis
                        }
            in
            ( { model | seed = seed }, Task.perform addBall Time.now )

        Add ball ->
            let
                guessOut =
                    GuessOut.add ball model.guessOut
            in
            ( { model | guessOut = guessOut }, Cmd.none )

        MakeGuess ->
            case GuessOut.makeGuess model.guessOut of
                Nothing ->
                    ( model, Cmd.none )

                Just ( ball, guessOut ) ->
                    let
                        latestResult =
                            ball.totalMillis
                                - GuessOut.currentMillis guessOut ball
                    in
                    ( { model
                        | guessOut = guessOut
                        , latestResult = Just latestResult
                      }
                    , Cmd.none
                    )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    let
        keyHandler key =
            case String.toLower key of
                "n" ->
                    Decode.succeed NextTheme

                "i" ->
                    Decode.succeed InvertTheme

                "enter" ->
                    Decode.succeed <|
                        if GuessOut.isEmpty model.guessOut then
                            RequestBall

                        else
                            MakeGuess

                _ ->
                    Decode.fail <| "Unhandled key " ++ key
    in
    Sub.batch
        [ GuessOut.animationTick Tick model.guessOut
        , BE.onKeyDown <|
            Decode.field "key" <|
                Decode.andThen keyHandler Decode.string
        ]



-- VIEW


view : Model -> Document Msg
view model =
    let
        viewLatestResult : Int -> Html Msg
        viewLatestResult latestResult =
            H.div [ A.class "latest-result" ]
                [ H.text (String.fromInt latestResult ++ "ms")
                ]

        viewTheme : Theme -> Html Msg
        viewTheme theme =
            H.div [ A.class "theme" ]
                [ Theme.view theme
                , H.button
                    [ A.tabindex -1, E.onClick NextTheme ]
                    [ H.text "N", H.span [] [ H.text "next" ] ]
                , H.button
                    [ A.tabindex -1, E.onClick InvertTheme ]
                    [ H.text "I", H.span [] [ H.text "inv." ] ]
                ]
    in
    { title = "Guess out!"
    , body =
        GuessOut.view model.guessOut
            [ E.onClick <|
                if GuessOut.isEmpty model.guessOut then
                    RequestBall

                else
                    MakeGuess
            ]
            :: List.filterMap identity
                [ Maybe.map viewTheme (List.head model.themes)
                , Maybe.map viewLatestResult model.latestResult
                ]
    }
