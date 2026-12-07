module Demo.Orbits exposing (Model, Msg, init, subscriptions, update, view)

{-| Planets and comets moved only by CSS animations. The detector reads their
positions from the DOM on every animation frame.
-}

import Browser.Dom as Dom
import Browser.Events
import Collidable exposing (Collidable)
import CollisionDetector exposing (CollisionDetector)
import Demo.Hits as Hits exposing (Hits)
import Demo.Ui as Ui
import Dict exposing (Dict)
import Html exposing (Html, div, li, ol, p, span, strong, text)
import Html.Attributes exposing (class, classList, id, style)


type alias Body =
    { id : String
    , name : String
    , color : String
    }


type alias Planet =
    { body : Body
    , size : Int
    , radius : Int
    , seconds : Float
    , reverse : Bool
    , center : ( Float, Float )
    }


type alias Comet =
    { body : Body
    , top : Float
    , seconds : Float
    , delay : Float
    }


leftSun : ( Float, Float )
leftSun =
    ( 34, 50 )


rightSun : ( Float, Float )
rightSun =
    ( 66, 50 )


planets : List Planet
planets =
    [ { body = { id = "ember", name = "Ember", color = "#fb923c" }, size = 26, radius = 95, seconds = 7, reverse = False, center = leftSun }
    , { body = { id = "tide", name = "Tide", color = "#38bdf8" }, size = 34, radius = 160, seconds = 12, reverse = True, center = leftSun }
    , { body = { id = "moss", name = "Moss", color = "#4ade80" }, size = 22, radius = 225, seconds = 17, reverse = False, center = leftSun }
    , { body = { id = "frost", name = "Frost", color = "#c4b5fd" }, size = 24, radius = 100, seconds = 8, reverse = True, center = rightSun }
    , { body = { id = "dune", name = "Dune", color = "#facc15" }, size = 32, radius = 170, seconds = 13, reverse = False, center = rightSun }
    , { body = { id = "bloom", name = "Bloom", color = "#f472b6" }, size = 20, radius = 230, seconds = 19, reverse = True, center = rightSun }
    ]


comets : List Comet
comets =
    [ { body = { id = "halley", name = "Halley", color = "#e2e8f0" }, top = 18, seconds = 9, delay = 0 }
    , { body = { id = "encke", name = "Encke", color = "#e2e8f0" }, top = 80, seconds = 12, delay = 3 }
    , { body = { id = "tempel", name = "Tempel", color = "#e2e8f0" }, top = 42, seconds = 10, delay = 6 }
    ]


bodies : List Body
bodies =
    List.map .body planets ++ List.map .body comets


names : Dict String String
names =
    bodies
        |> List.map (\b -> ( b.id, b.name ))
        |> Dict.fromList


type alias Model =
    { collisionDetector : CollisionDetector Msg
    , now : Float
    , hits : Hits
    , log : List String
    }


type Msg
    = CollisionDetectorMsg (CollisionDetector.Msg Msg)
    | DomError Dom.Error
    | Frame Float
    | Impact (Collidable Msg) (Collidable Msg)


init : ( Model, Cmd Msg )
init =
    let
        detector : CollisionDetector Msg
        detector =
            CollisionDetector.collisionDetector CollisionDetectorMsg DomError
    in
    ( { collisionDetector = detector
      , now = 0
      , hits = Hits.empty
      , log = []
      }
    , bodies
        |> List.map
            (\b ->
                CollisionDetector.addCollidable
                    (Collidable.collidable b.id |> Collidable.withCollisionEvent Impact)
                    detector
            )
        |> Cmd.batch
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        CollisionDetectorMsg cdMsg ->
            CollisionDetector.update cdMsg model

        DomError _ ->
            ( model, Cmd.none )

        Frame delta ->
            ( { model | now = model.now + delta }, Cmd.none )

        Impact self other ->
            let
                selfId : String
                selfId =
                    Collidable.pickId self

                otherId : String
                otherId =
                    Collidable.pickId other

                ( hits, isNew ) =
                    Hits.record model.now selfId model.hits
            in
            ( { model
                | hits = hits
                , log =
                    -- Both bodies get the event: log the pair only once.
                    if isNew && selfId < otherId then
                        (nameOf selfId ++ " × " ++ nameOf otherId) :: List.take 5 model.log

                    else
                        model.log
              }
            , Cmd.none
            )


nameOf : String -> String
nameOf id =
    Dict.get id names |> Maybe.withDefault id


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ CollisionDetector.tickOnAnimationFrame model.collisionDetector
        , Browser.Events.onAnimationFrameDelta Frame
        ]



-- VIEW


view : Bool -> Model -> Html Msg
view debug model =
    div [ class "stage space" ]
        (List.concat
            [ [ viewSun leftSun, viewSun rightSun ]
            , List.map (viewPlanet model) planets
            , List.map (viewComet model) comets
            , [ viewPanel model
              , Ui.debugLayer debug (List.map .id bodies) model.collisionDetector
              ]
            ]
        )


percent : Float -> String
percent value =
    String.fromFloat value ++ "%"


offset : Float -> Int -> String
offset center pixels =
    "calc(" ++ percent center ++ " - " ++ String.fromInt pixels ++ "px)"


viewSun : ( Float, Float ) -> Html Msg
viewSun ( x, y ) =
    div [ class "sun", style "left" (offset x 30), style "top" (offset y 30) ] []


viewPlanet : Model -> Planet -> Html Msg
viewPlanet model planet =
    let
        ( x, y ) =
            planet.center

        half : Int
        half =
            planet.size // 2
    in
    div
        [ class "orbit"
        , style "left" (offset x planet.radius)
        , style "top" (offset y planet.radius)
        , style "width" (String.fromInt (planet.radius * 2) ++ "px")
        , style "height" (String.fromInt (planet.radius * 2) ++ "px")
        , style "animation-duration" (String.fromFloat planet.seconds ++ "s")
        , style "animation-direction"
            (if planet.reverse then
                "reverse"

             else
                "normal"
            )
        ]
        [ div
            [ id planet.body.id
            , classList [ ( "planet", True ), ( "hit", Hits.isHot model.now planet.body.id model.hits ) ]
            , style "color" planet.body.color
            , style "width" (String.fromInt planet.size ++ "px")
            , style "height" (String.fromInt planet.size ++ "px")
            , style "top" (String.fromInt -half ++ "px")
            , style "left" (offset 50 half)
            ]
            []
        ]


viewComet : Model -> Comet -> Html Msg
viewComet model comet =
    div
        [ id comet.body.id
        , classList [ ( "comet", True ), ( "hit", Hits.isHot model.now comet.body.id model.hits ) ]
        , style "top" (percent comet.top)
        , style "animation-duration" (String.fromFloat comet.seconds ++ "s")
        , style "animation-delay" (String.fromFloat comet.delay ++ "s")
        ]
        []


viewPanel : Model -> Html Msg
viewPanel model =
    let
        ranking : List Body
        ranking =
            bodies
                |> List.sortBy (\b -> -(Hits.count b.id model.hits))
                |> List.take 5
    in
    div [ class "panel" ]
        [ p [ class "panel-title" ] [ text "Impacts" ]
        , ol [ class "ranking" ]
            (List.map
                (\b ->
                    li []
                        [ span [ class "dot", style "color" b.color ] []
                        , span [ class "ranking-name" ] [ text b.name ]
                        , strong [] [ text (String.fromInt (Hits.count b.id model.hits)) ]
                        ]
                )
                ranking
            )
        , p [ class "panel-title" ] [ text "Latest" ]
        , if List.isEmpty model.log then
            p [ class "muted" ] [ text "Waiting for the first impact…" ]

          else
            ol [ class "log" ] (List.map (\entry -> li [] [ text entry ]) model.log)
        ]
