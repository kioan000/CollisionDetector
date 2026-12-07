module Demo.Dodge exposing (Model, Msg, init, subscriptions, update, view)

{-| A small game: steer the ship and avoid the meteors. The meteors fall
through CSS animations, and the ship moves with the keyboard.
-}

import Browser.Dom as Dom
import Browser.Events
import Collidable exposing (Collidable)
import CollisionDetector exposing (CollisionDetector)
import Demo.Ui as Ui
import Html exposing (Html, button, div, h2, p, span, strong, text)
import Html.Attributes exposing (class, classList, id, style)
import Html.Events exposing (onClick)
import Html.Keyed as Keyed
import Json.Decode as Decode


type alias Meteor =
    { id : String
    , left : Float
    , size : Int
    , seconds : Float
    , delay : Float
    , path : String
    }


meteorCount : Int
meteorCount =
    14


{-| Meteors with varied positions, speeds and paths. The run number shifts the
positions, so every game looks different without random numbers. The path is
the name of a CSS animation: straight down, or down with a drift sideways.
-}
meteorsFor : Int -> List Meteor
meteorsFor run =
    List.range 0 (meteorCount - 1)
        |> List.map
            (\i ->
                { id = meteorId i
                , left = toFloat (6 + modBy 88 (i * 37 + 11 + run * 23))
                , size = 22 + modBy 4 i * 9
                , seconds = 2.4 + toFloat (modBy 5 (i * 3 + run)) * 0.45
                , delay = toFloat i * 0.4
                , path =
                    case modBy 3 (i + run) of
                        0 ->
                            "fall"

                        1 ->
                            "fall-left"

                        _ ->
                            "fall-right"
                }
            )


meteorId : Int -> String
meteorId i =
    "meteor-" ++ String.fromInt i


meteorIds : List String
meteorIds =
    List.range 0 (meteorCount - 1) |> List.map meteorId


shipId : String
shipId =
    "ship"


maxLives : Int
maxLives =
    3


type State
    = Ready
    | Playing { startedAt : Float, lives : Int, safeUntil : Float }
    | Over Int


type alias Model =
    { collisionDetector : CollisionDetector Msg
    , now : Float
    , state : State
    , shipX : Float
    , left : Bool
    , right : Bool
    , run : Int
    , best : Int
    , shakeUntil : Float
    }


type Msg
    = CollisionDetectorMsg (CollisionDetector.Msg Msg)
    | DomError Dom.Error
    | Frame Float
    | Key String Bool
    | Start
    | ShipHit (Collidable Msg) (Collidable Msg)


emptyDetector : CollisionDetector Msg
emptyDetector =
    CollisionDetector.collisionDetector CollisionDetectorMsg DomError


init : ( Model, Cmd Msg )
init =
    ( { collisionDetector = emptyDetector
      , now = 0
      , state = Ready
      , shipX = 50
      , left = False
      , right = False
      , run = 0
      , best = 0
      , shakeUntil = 0
      }
    , Cmd.none
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        CollisionDetectorMsg cdMsg ->
            CollisionDetector.update cdMsg model

        DomError _ ->
            ( model, Cmd.none )

        Frame delta ->
            ( { model | now = model.now + delta } |> moveShip delta, Cmd.none )

        Key key isDown ->
            if List.member key [ "ArrowLeft", "a", "A" ] then
                ( { model | left = isDown }, Cmd.none )

            else if List.member key [ "ArrowRight", "d", "D" ] then
                ( { model | right = isDown }, Cmd.none )

            else if isDown && List.member key [ " ", "Enter" ] then
                start model

            else
                ( model, Cmd.none )

        Start ->
            start model

        ShipHit _ _ ->
            case model.state of
                Playing game ->
                    if model.now < game.safeUntil then
                        ( model, Cmd.none )

                    else if game.lives <= 1 then
                        let
                            final : Int
                            final =
                                score model.now game.startedAt
                        in
                        ( { model
                            | state = Over final
                            , best = max model.best final
                            , shakeUntil = model.now + 500

                            -- A new, empty detector stops the checks until the next run.
                            , collisionDetector = emptyDetector
                          }
                        , Cmd.none
                        )

                    else
                        ( { model
                            | state = Playing { game | lives = game.lives - 1, safeUntil = model.now + 1500 }
                            , shakeUntil = model.now + 400
                          }
                        , Cmd.none
                        )

                _ ->
                    ( model, Cmd.none )


start : Model -> ( Model, Cmd Msg )
start model =
    case model.state of
        Playing _ ->
            ( model, Cmd.none )

        _ ->
            ( { model
                | state = Playing { startedAt = model.now, lives = maxLives, safeUntil = model.now + 1000 }
                , run = model.run + 1
                , shipX = 50
                , collisionDetector = emptyDetector
              }
            , Cmd.batch
                (CollisionDetector.addCollidable
                    (Collidable.collidable shipId |> Collidable.withCollisionEvent ShipHit)
                    emptyDetector
                    :: List.map (\id -> CollisionDetector.addCollidable (Collidable.collidable id) emptyDetector) meteorIds
                )
            )


moveShip : Float -> Model -> Model
moveShip delta model =
    case model.state of
        Playing _ ->
            let
                direction : Float
                direction =
                    (if model.right then
                        1

                     else
                        0
                    )
                        - (if model.left then
                            1

                           else
                            0
                          )
            in
            { model | shipX = clamp 4 96 (model.shipX + direction * 0.065 * delta) }

        _ ->
            model


score : Float -> Float -> Int
score now startedAt =
    floor ((now - startedAt) / 100)


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ CollisionDetector.tickOnAnimationFrame model.collisionDetector
        , Browser.Events.onAnimationFrameDelta Frame
        , Browser.Events.onKeyDown (Decode.map (\k -> Key k True) (Decode.field "key" Decode.string))
        , Browser.Events.onKeyUp (Decode.map (\k -> Key k False) (Decode.field "key" Decode.string))
        ]



-- VIEW


view : Bool -> Model -> Html Msg
view debug model =
    div [ classList [ ( "stage", True ), ( "sky", True ), ( "shake", model.now < model.shakeUntil ) ] ]
        [ div [ class "stars" ] []
        , viewHud model
        , case model.state of
            Playing _ ->
                Keyed.node "div"
                    [ class "meteors" ]
                    (List.map (\m -> ( String.fromInt model.run ++ m.id, viewMeteor m )) (meteorsFor model.run))

            _ ->
                text ""
        , div
            [ id shipId
            , classList
                [ ( "ship", True )
                , ( "blink"
                  , case model.state of
                        Playing game ->
                            model.now < game.safeUntil

                        _ ->
                            False
                  )
                ]
            , style "left" ("calc(" ++ String.fromFloat model.shipX ++ "% - 22px)")
            ]
            []
        , viewOverlay model
        , Ui.debugLayer debug (shipId :: meteorIds) model.collisionDetector
        ]


viewHud : Model -> Html Msg
viewHud model =
    let
        ( lives, current ) =
            case model.state of
                Playing game ->
                    ( game.lives, score model.now game.startedAt )

                Over final ->
                    ( 0, final )

                Ready ->
                    ( maxLives, 0 )
    in
    div [ class "hud" ]
        [ span [ class "lives" ]
            [ text (String.repeat lives "♥")
            , span [ class "lost" ] [ text (String.repeat (maxLives - lives) "♥") ]
            ]
        , span [] [ text "Score ", strong [] [ text (String.fromInt current) ] ]
        , span [] [ text "Best ", strong [] [ text (String.fromInt model.best) ] ]
        ]


viewMeteor : Meteor -> Html Msg
viewMeteor meteor =
    div
        [ id meteor.id
        , class "meteor"
        , style "left" ("calc(" ++ String.fromFloat meteor.left ++ "% - " ++ String.fromInt (meteor.size // 2) ++ "px)")
        , style "animation-name" meteor.path
        , style "width" (String.fromInt meteor.size ++ "px")
        , style "height" (String.fromInt meteor.size ++ "px")
        , style "animation-duration" (String.fromFloat meteor.seconds ++ "s")
        , style "animation-delay" (String.fromFloat meteor.delay ++ "s")
        ]
        []


viewOverlay : Model -> Html Msg
viewOverlay model =
    case model.state of
        Playing _ ->
            text ""

        Ready ->
            div [ class "overlay" ]
                [ h2 [] [ text "Meteor shower" ]
                , p [] [ text "Steer with ← → or A / D. Each meteor you touch costs a life." ]
                , button [ class "primary", onClick Start ] [ text "Start" ]
                , p [ class "muted" ] [ text "or press Space" ]
                ]

        Over final ->
            div [ class "overlay" ]
                [ h2 [] [ text "Game over" ]
                , p [] [ text ("You scored " ++ String.fromInt final ++ ".") ]
                , button [ class "primary", onClick Start ] [ text "Play again" ]
                , p [ class "muted" ] [ text "or press Space" ]
                ]
