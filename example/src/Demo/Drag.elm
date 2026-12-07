module Demo.Drag exposing (Model, Msg, init, subscriptions, update, view)

{-| Drag a card onto one of the trays. A tray lights up while the card overlaps
it, and dropping the card counts on the tray that is lit.
-}

import Browser.Dom as Dom
import Browser.Events
import Collidable exposing (Collidable)
import CollisionDetector exposing (CollisionDetector)
import Demo.Hits as Hits exposing (Hits)
import Demo.Ui as Ui
import Dict exposing (Dict)
import Html exposing (Html, div, span, strong, text)
import Html.Attributes exposing (class, classList, id, style)
import Html.Events exposing (preventDefaultOn)
import Html.Keyed as Keyed
import Json.Decode as Decode exposing (Decoder)


type alias Position =
    { x : Float
    , y : Float
    }


type alias Tray =
    { id : String
    , label : String
    , color : String
    }


trays : List Tray
trays =
    [ { id = "tray-inbox", label = "Inbox", color = "#38bdf8" }
    , { id = "tray-later", label = "Later", color = "#a78bfa" }
    , { id = "tray-archive", label = "Archive", color = "#34d399" }
    , { id = "tray-trash", label = "Trash", color = "#fb7185" }
    ]


cardId : String
cardId =
    "drag-card"


home : Position
home =
    { x = 72, y = 150 }


type alias Model =
    { collisionDetector : CollisionDetector Msg
    , now : Float
    , card : Position
    , drag : Maybe { mouse : Position, card : Position }
    , hits : Hits
    , drops : Dict String Int
    , lastDrop : Maybe ( Int, Tray )
    }


type Msg
    = CollisionDetectorMsg (CollisionDetector.Msg Msg)
    | DomError Dom.Error
    | Frame Float
    | DragStart Position
    | DragMove Position
    | DragEnd
    | CardTouched (Collidable Msg) (Collidable Msg)


init : ( Model, Cmd Msg )
init =
    let
        detector : CollisionDetector Msg
        detector =
            CollisionDetector.collisionDetector CollisionDetectorMsg DomError
    in
    ( { collisionDetector = detector
      , now = 0
      , card = home
      , drag = Nothing
      , hits = Hits.empty
      , drops = Dict.empty
      , lastDrop = Nothing
      }
    , Cmd.batch
        (CollisionDetector.addCollidable
            (Collidable.collidable cardId |> Collidable.withCollisionEvent CardTouched)
            detector
            :: List.map (\tray -> CollisionDetector.addCollidable (Collidable.collidable tray.id) detector) trays
        )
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

        DragStart mouse ->
            ( { model | drag = Just { mouse = mouse, card = model.card } }, Cmd.none )

        DragMove mouse ->
            case model.drag of
                Just drag ->
                    ( { model
                        | card =
                            { x = drag.card.x + mouse.x - drag.mouse.x
                            , y = drag.card.y + mouse.y - drag.mouse.y
                            }
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        DragEnd ->
            let
                target : Maybe Tray
                target =
                    trays
                        |> List.filter (\tray -> Hits.isHot model.now tray.id model.hits)
                        |> List.head

                dropCount : Int
                dropCount =
                    Dict.values model.drops |> List.sum
            in
            ( { model
                | drag = Nothing
                , card = home
                , drops =
                    case target of
                        Just tray ->
                            Dict.update tray.id (Maybe.withDefault 0 >> (+) 1 >> Just) model.drops

                        Nothing ->
                            model.drops
                , lastDrop =
                    case target of
                        Just tray ->
                            Just ( dropCount + 1, tray )

                        Nothing ->
                            model.lastDrop
              }
            , Cmd.none
            )

        CardTouched _ other ->
            ( { model | hits = Tuple.first (Hits.record model.now (Collidable.pickId other) model.hits) }
            , Cmd.none
            )


mousePosition : Decoder Position
mousePosition =
    Decode.map2 Position
        (Decode.field "clientX" Decode.float)
        (Decode.field "clientY" Decode.float)


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ CollisionDetector.tickOnAnimationFrame model.collisionDetector
        , Browser.Events.onAnimationFrameDelta Frame
        , case model.drag of
            Just _ ->
                Sub.batch
                    [ Browser.Events.onMouseMove (Decode.map DragMove mousePosition)
                    , Browser.Events.onMouseUp (Decode.succeed DragEnd)
                    ]

            Nothing ->
                Sub.none
        ]



-- VIEW


px : Float -> String
px value =
    String.fromFloat value ++ "px"


view : Bool -> Model -> Html Msg
view debug model =
    let
        touching : Bool
        touching =
            List.any (\tray -> Hits.isHot model.now tray.id model.hits) trays
    in
    div [ class "stage desk" ]
        [ div [ class "trays" ] (List.map (viewTray model) trays)
        , div
            [ id cardId
            , classList
                [ ( "card", True )
                , ( "dragging", model.drag /= Nothing )
                , ( "touching", touching )
                ]
            , style "left" (px model.card.x)
            , style "top" (px model.card.y)
            , preventDefaultOn "mousedown" (Decode.map (\p -> ( DragStart p, True )) mousePosition)
            ]
            [ span [ class "card-icon" ] [ text "PDF" ]
            , span [ class "card-text" ]
                [ strong [] [ text "Quarterly report" ]
                , span [ class "muted" ] [ text "2.4 MB · drag me" ]
                ]
            ]
        , viewToast model.lastDrop
        , Ui.debugLayer debug (cardId :: List.map .id trays) model.collisionDetector
        ]


viewTray : Model -> Tray -> Html Msg
viewTray model tray =
    div
        [ id tray.id
        , classList [ ( "tray", True ), ( "hot", Hits.isHot model.now tray.id model.hits ) ]
        , style "color" tray.color
        ]
        [ span [ class "tray-label" ] [ text tray.label ]
        , strong [ class "tray-count" ] [ text (String.fromInt (Dict.get tray.id model.drops |> Maybe.withDefault 0)) ]
        ]


viewToast : Maybe ( Int, Tray ) -> Html Msg
viewToast lastDrop =
    -- The key changes on every drop, so the element is recreated and its CSS animation plays again.
    Keyed.node "div"
        [ class "toast-slot" ]
        (case lastDrop of
            Just ( n, tray ) ->
                [ ( String.fromInt n
                  , div [ class "toast", style "color" tray.color ] [ text ("Moved to " ++ tray.label) ]
                  )
                ]

            Nothing ->
                []
        )
