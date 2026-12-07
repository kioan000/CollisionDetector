module Demo.Scroll exposing (Model, Msg, init, update, view)

{-| A fixed sensor line over a scrolling article. Each scroll event runs a
check with `tickEvent`, and the chapter under the sensor becomes the active
one. No animation frames are involved.
-}

import Browser.Dom as Dom
import Collidable exposing (Collidable)
import CollisionDetector exposing (CollisionDetector)
import Demo.Ui as Ui
import Html exposing (Html, article, div, h3, li, ol, p, span, text)
import Html.Attributes exposing (class, classList, id)
import Html.Events exposing (on)
import Json.Decode as Decode
import Process
import Task


type alias Chapter =
    { id : String
    , title : String
    , body : String
    }


chapters : List Chapter
chapters =
    [ { id = "ch-track"
      , title = "Track any element"
      , body = "Give the detector the id of a DOM element. It looks the element up with Browser.Dom and keeps its bounding box, so the element can be laid out, animated or moved however you like."
      }
    , { id = "ch-ticks"
      , title = "You choose when to check"
      , body = "A check runs on each tick. This page sends a tick from the scroll event with tickEvent; the other demos use tickOnAnimationFrame to check on every frame."
      }
    , { id = "ch-messages"
      , title = "Collisions are messages"
      , body = "withCollisionEvent attaches a message constructor to an element. When it touches another tracked element, your update receives that message with both elements."
      }
    , { id = "ch-sensor"
      , title = "This sensor is an element too"
      , body = "The line across the page is an ordinary div with a collision event. Each chapter it touches becomes the active one in the outline on the left."
      }
    , { id = "ch-debug"
      , title = "See what the detector sees"
      , body = "Turn on the debug view in the header to draw the bounding boxes the detector holds. They move only when a tick refreshes them."
      }
    , { id = "ch-boxes"
      , title = "Axis-aligned boxes"
      , body = "The detector compares the rectangles that the browser reports. A rotated or round element collides on the rectangle around it."
      }
    , { id = "ch-next"
      , title = "Coming next"
      , body = "A quadtree to compare each element only with its neighbours, so pages with many tracked elements stay cheap."
      }
    ]


sensorId : String
sensorId =
    "scroll-sensor"


type alias Model =
    { collisionDetector : CollisionDetector Msg
    , active : Maybe String
    }


type Msg
    = CollisionDetectorMsg (CollisionDetector.Msg Msg)
    | DomError Dom.Error
    | SensorHit (Collidable Msg) (Collidable Msg)
    | Scrolled


init : ( Model, Cmd Msg )
init =
    let
        detector : CollisionDetector Msg
        detector =
            CollisionDetector.collisionDetector CollisionDetectorMsg DomError
    in
    ( { collisionDetector = detector
      , active = Nothing
      }
    , Cmd.batch
        (CollisionDetector.addCollidable
            (Collidable.collidable sensorId |> Collidable.withCollisionEvent SensorHit)
            detector
            :: List.map (\chapter -> CollisionDetector.addCollidable (Collidable.collidable chapter.id) detector) chapters
            -- One check after the elements are tracked, before the first scroll.
            ++ [ Process.sleep 200 |> Task.perform (\_ -> CollisionDetector.tickEvent detector) ]
        )
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        CollisionDetectorMsg cdMsg ->
            CollisionDetector.update cdMsg model

        DomError _ ->
            ( model, Cmd.none )

        SensorHit _ chapter ->
            ( { model | active = Just (Collidable.pickId chapter) }, Cmd.none )

        Scrolled ->
            -- A tick compares the boxes measured on the previous tick, then
            -- measures them again. One more tick after the scroll settles makes
            -- the last position count too.
            ( model
            , Cmd.batch
                [ Task.perform (\_ -> CollisionDetector.tickEvent model.collisionDetector) (Task.succeed ())
                , Process.sleep 150 |> Task.perform (\_ -> CollisionDetector.tickEvent model.collisionDetector)
                ]
            )



-- VIEW


view : Bool -> Model -> Html Msg
view debug model =
    div [ class "stage reader" ]
        [ ol [ class "outline" ] (List.indexedMap (viewOutlineItem model) chapters)
        , div [ class "viewport" ]
            [ div
                [ class "scroller"
                , on "scroll" (Decode.succeed Scrolled)
                ]
                (div [ class "spacer" ] [] :: List.indexedMap (viewChapter model) chapters ++ [ div [ class "spacer" ] [] ])
            , div [ id sensorId, class "sensor" ] [ span [] [ text "sensor" ] ]
            ]
        , Ui.debugLayer debug (sensorId :: List.map .id chapters) model.collisionDetector
        ]


viewOutlineItem : Model -> Int -> Chapter -> Html Msg
viewOutlineItem model index chapter =
    li [ classList [ ( "active", model.active == Just chapter.id ) ] ]
        [ span [ class "outline-index" ] [ text (String.fromInt (index + 1)) ]
        , text chapter.title
        ]


viewChapter : Model -> Int -> Chapter -> Html Msg
viewChapter model index chapter =
    article [ id chapter.id, classList [ ( "chapter", True ), ( "active", model.active == Just chapter.id ) ] ]
        [ span [ class "chapter-index" ] [ text ("0" ++ String.fromInt (index + 1)) ]
        , h3 [] [ text chapter.title ]
        , p [] [ text chapter.body ]
        ]
