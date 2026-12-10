module Demo.Drive exposing (Model, Msg, init, subscriptions, update, view)

{-| A small car waits on a long road. Scrolling down brings it to the middle
of the view, where it starts to follow you; scrolling back up reverses it to
the start line, and scrolling far enough down parks it.

The scroll position decides where the car is drawn. Collisions decide what
the car does: touching the middle of the view starts it, touching the start
line or the curb of the parking space stops it. Each scroll event runs a check
with `tickEvent`.

-}

import Browser.Dom as Dom
import Browser.Events
import Collidable exposing (Collidable)
import CollisionDetector exposing (CollisionDetector)
import Demo.Ui as Ui
import Html exposing (Html, div, h2, p, span, text)
import Html.Attributes exposing (class, classList, id, style)
import Html.Events exposing (on)
import Json.Decode as Decode exposing (Decoder)
import Process
import Svg exposing (Svg)
import Svg.Attributes as SA
import Task



-- LAYOUT


scrollerId : String
scrollerId =
    "drive-scroller"


carId : String
carId =
    "drive-car"


{-| Everything above the middle of the view, and far beyond its top edge, so
a fast scroll that throws the car past the middle still touches it.
-}
sensorId : String
sensorId =
    "drive-sensor"


startLineId : String
startLineId =
    "drive-start-line"


curbId : String
curbId =
    "drive-curb"


carWidth : Float
carWidth =
    68


carHeight : Float
carHeight =
    116


{-| The car waits just below the first screen, so it shows up once you scroll.
-}
startY : Float -> Float
startY viewHeight =
    viewHeight + 80


roadLength : Float
roadLength =
    2400


lotY : Float -> Float
lotY viewHeight =
    startY viewHeight + roadLength


{-| Long enough for the parking space to reach the middle of the view.
-}
contentHeight : Float -> Float
contentHeight viewHeight =
    lotY viewHeight + carHeight + 140 + viewHeight / 2



-- MODEL


type CarState
    = AtStart
    | Following
    | Parked


type Direction
    = Up
    | Down


type alias Model =
    { collisionDetector : CollisionDetector Msg
    , car : CarState
    , viewHeight : Float
    , scrollTop : Float
    , direction : Direction
    , moving : Bool
    , lastScroll : Int
    }


type Msg
    = CollisionDetectorMsg (CollisionDetector.Msg Msg)
    | DomError Dom.Error
    | GotViewport Float
    | Resized
    | Scrolled Float Float
    | Settled Int
    | CarTouched (Collidable Msg) (Collidable Msg)


init : ( Model, Cmd Msg )
init =
    let
        detector : CollisionDetector Msg
        detector =
            CollisionDetector.collisionDetector CollisionDetectorMsg DomError
    in
    ( { collisionDetector = detector
      , car = AtStart
      , viewHeight = 600
      , scrollTop = 0
      , direction = Down
      , moving = False
      , lastScroll = 0
      }
    , Cmd.batch
        [ measureView
        , CollisionDetector.addCollidable (Collidable.collidable carId |> Collidable.withCollisionEvent CarTouched) detector
        , CollisionDetector.addCollidable (Collidable.collidable sensorId) detector
        , CollisionDetector.addCollidable (Collidable.collidable startLineId) detector
        , CollisionDetector.addCollidable (Collidable.collidable curbId) detector
        ]
    )


{-| The page is laid out from the height of the view: the car waits just
below the first screen.
-}
measureView : Cmd Msg
measureView =
    Dom.getViewportOf scrollerId
        |> Task.attempt
            (\result ->
                case result of
                    Ok viewport ->
                        GotViewport viewport.viewport.height

                    Err err ->
                        DomError err
            )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Browser.Events.onResize (\_ _ -> Resized)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        CollisionDetectorMsg cdMsg ->
            CollisionDetector.update cdMsg model

        DomError _ ->
            ( model, Cmd.none )

        GotViewport height ->
            ( { model | viewHeight = height }, Cmd.none )

        Resized ->
            ( model, measureView )

        Scrolled scrollTop viewHeight ->
            let
                direction : Direction
                direction =
                    if scrollTop > model.scrollTop then
                        Down

                    else if scrollTop < model.scrollTop then
                        Up

                    else
                        model.direction
            in
            ( { model
                | scrollTop = scrollTop
                , viewHeight = viewHeight
                , direction = direction
                , moving = True
                , lastScroll = model.lastScroll + 1
              }
            , Cmd.batch
                [ Task.perform (\_ -> CollisionDetector.tickEvent model.collisionDetector) (Task.succeed ())
                , Process.sleep 160 |> Task.perform (\_ -> Settled (model.lastScroll + 1))
                ]
            )

        Settled scroll ->
            if scroll == model.lastScroll then
                -- A tick compares the boxes measured on the previous tick, so
                -- one more after the scroll stops makes the last position count.
                ( { model | moving = False }
                , Task.perform (\_ -> CollisionDetector.tickEvent model.collisionDetector) (Task.succeed ())
                )

            else
                ( model, Cmd.none )

        CarTouched _ other ->
            ( { model | car = react (Collidable.pickId other) model }, Cmd.none )


{-| What the car does when it touches another element, given where the user
is scrolling.
-}
react : String -> Model -> CarState
react otherId model =
    case ( model.car, model.direction ) of
        ( AtStart, Down ) ->
            if otherId == sensorId then
                Following

            else
                model.car

        ( Parked, Up ) ->
            -- Parked, the car stays in the sensor while you scroll past it:
            -- it leaves only once the middle of the view comes back up to it.
            if otherId == sensorId && middleY model < lotY model.viewHeight then
                Following

            else
                model.car

        ( Following, Up ) ->
            if otherId == startLineId then
                AtStart

            else
                model.car

        ( Following, Down ) ->
            if otherId == curbId then
                Parked

            else
                model.car

        _ ->
            model.car


{-| Where the car would be to sit in the middle of the view.
-}
middleY : Model -> Float
middleY model =
    model.scrollTop + model.viewHeight / 2 - carHeight / 2


{-| The car's top edge in the scrolling page. The road keeps it between the
start line and the parking space.
-}
carY : Model -> Float
carY model =
    case model.car of
        AtStart ->
            startY model.viewHeight

        Parked ->
            lotY model.viewHeight

        Following ->
            clamp (startY model.viewHeight) (lotY model.viewHeight) (middleY model)


{-| While the car follows the middle of the view it is drawn over the
scrolling page, not in it: the browser scrolls the page before Elm can move
the car, and the car would shake.
-}
pinnedToView : Model -> Bool
pinnedToView model =
    let
        y : Float
        y =
            middleY model
    in
    model.car == Following && y > startY model.viewHeight && y < lotY model.viewHeight


{-| The lights stay on while the car follows you, even when you stop
scrolling: the headlights after a scroll down, the reverse lights after a
scroll up.
-}
reversing : Model -> Bool
reversing model =
    model.car == Following && model.direction == Up


driving : Model -> Bool
driving model =
    model.car == Following && model.direction == Down


{-| How far along the road the car is, from 0 to 1.
-}
progress : Model -> Float
progress model =
    clamp 0 1 ((carY model - startY model.viewHeight) / roadLength)



-- VIEW


view : Bool -> Model -> Html Msg
view debug model =
    div [ class "stage drive" ]
        [ div
            [ id scrollerId
            , class "drive-scroller"
            , on "scroll" scrollDecoder
            ]
            [ div [ class "drive-page", style "height" (px (contentHeight model.viewHeight)) ]
                (viewIntro model
                    :: viewRoad model
                    :: viewScenery model
                    ++ viewSigns model
                    ++ viewNotes model
                    ++ [ viewLot model
                       , viewStartLine model
                       , if pinnedToView model then
                            text ""

                         else
                            viewCar model [ style "top" (px (carY model)) ]
                       ]
                )
            ]
        , div [ class "drive-overlay" ]
            [ div [ id sensorId, class "drive-sensor" ] []
            , if pinnedToView model then
                viewCar model [ class "pinned" ]

              else
                text ""
            ]
        , viewHud model
        , Ui.debugLayer debug [ carId, sensorId, startLineId, curbId ] model.collisionDetector
        ]


scrollDecoder : Decoder Msg
scrollDecoder =
    Decode.map2 Scrolled
        (Decode.at [ "target", "scrollTop" ] Decode.float)
        (Decode.at [ "target", "clientHeight" ] Decode.float)


px : Float -> String
px value =
    String.fromFloat value ++ "px"


{-| A horizontal position measured from the middle of the road.
-}
fromRoad : Float -> String
fromRoad offset =
    "calc(50% + " ++ px offset ++ ")"


viewIntro : Model -> Html Msg
viewIntro model =
    div [ class "drive-intro", style "height" (px model.viewHeight) ]
        [ div [ class "drive-stars" ] (List.repeat 9 (span [] []))
        , div [ class "drive-moon" ] []
        , div [ class "drive-cloud one" ] []
        , div [ class "drive-cloud two" ] []
        , div [ class "drive-cloud three" ] []
        , div [ class "drive-hills" ]
            [ span [ class "drive-hill back one" ] []
            , span [ class "drive-hill back two" ] []
            , span [ class "drive-hill three" ] []
            , span [ class "drive-hill four" ] []
            , span [ class "drive-hill five" ] []
            ]
        , span [ class "drive-kicker" ] [ text "A short night drive" ]
        , h2 [] [ text "Take it for a spin" ]
        , p [] [ text "A little red car is waiting down the road. Scroll to pick it up, and bring it to the parking lot." ]
        , div [ class "drive-mouse" ] [ span [] [] ]
        , span [ class "drive-hint" ] [ text "Scroll down" ]
        ]


roadTop : Model -> Float
roadTop model =
    startY model.viewHeight - 220


viewRoad : Model -> Html Msg
viewRoad model =
    div
        [ class "drive-road"
        , style "top" (px (roadTop model))
        , style "height" (px (lotY model.viewHeight - roadTop model))
        ]
        []


{-| Trees, flower beds and street lamps on both sides of the road. Their places come from
a fixed sequence, so they stay put between renders.
-}
viewScenery : Model -> List (Html Msg)
viewScenery model =
    let
        top : Float
        top =
            roadTop model

        trees : List (Html Msg)
        trees =
            List.range 0 (round ((lotY model.viewHeight - top) / 95))
                |> List.map
                    (\i ->
                        let
                            side : Float
                            side =
                                if modBy 2 i == 0 then
                                    -1

                                else
                                    1

                            size : Float
                            size =
                                toFloat (44 + modBy 5 (i * 3) * 9)

                            distance : Float
                            distance =
                                toFloat (130 + modBy 7 (i * 5) * 34)
                        in
                        div
                            [ class "drive-tree"
                            , style "top" (px (top + toFloat i * 95 + toFloat (modBy 3 i * 17)))
                            , style "left" (fromRoad (side * distance - size / 2))
                            , style "width" (px size)
                            , style "height" (px size)
                            ]
                            []
                    )

        flowers : List (Html Msg)
        flowers =
            List.range 0 (round ((lotY model.viewHeight - top) / 340) - 1)
                |> List.map
                    (\i ->
                        div
                            [ classList [ ( "drive-flowers", True ), ( "right", modBy 2 i == 1 ) ]
                            , style "top" (px (top + 120 + toFloat i * 340))
                            ]
                            [ span [] [], span [] [], span [] [] ]
                    )

        lamps : List (Html Msg)
        lamps =
            List.range 0 (round ((lotY model.viewHeight - top) / 340) - 1)
                |> List.map
                    (\i ->
                        div
                            [ classList [ ( "drive-lamp", True ), ( "right", modBy 2 i == 0 ) ]
                            , style "top" (px (top + 290 + toFloat i * 340))
                            ]
                            [ span [] [] ]
                    )
    in
    trees ++ flowers ++ lamps


viewSigns : Model -> List (Html Msg)
viewSigns model =
    List.map
        (\offset ->
            div [ class "drive-sign", style "top" (px (startY model.viewHeight + offset)) ]
                [ span [ class "drive-sign-p" ] [ text "P" ]
                , span [] [ text (String.fromFloat ((roadLength - offset) / 1000) ++ " km") ]
                ]
        )
        [ 600, 1200, 1800 ]


viewNotes : Model -> List (Html Msg)
viewNotes model =
    List.indexedMap
        (\index ( offset, note ) ->
            div [ class "drive-note", style "top" (px (startY model.viewHeight + offset)) ]
                [ span [ class "drive-note-index" ] [ text (String.fromInt (index + 1)) ]
                , p [] [ text note ]
                ]
        )
        [ ( 260, "The car joins you when it touches the middle of the view. That middle is an element too, tracked like the car." )
        , ( 1000, "Scroll up and the reverse lights come on. Take the car back to the start line and it stays there." )
        , ( 1800, "The scroll position says where to draw the car. Collisions say when it starts and when it stops." )
        ]


viewStartLine : Model -> Html Msg
viewStartLine model =
    div
        [ id startLineId
        , class "drive-start-line"
        , style "top" (px (startY model.viewHeight - 3))
        ]
        [ span [] [ text "START" ] ]


viewLot : Model -> Html Msg
viewLot model =
    div
        [ classList [ ( "drive-lot", True ), ( "parked", model.car == Parked ) ]
        , style "top" (px (lotY model.viewHeight - lotInset))
        ]
        [ div [ class "drive-lot-sign" ] [ span [] [ text "P" ] ]
        , div [ class "drive-stalls" ]
            [ div [ class "drive-stall" ] [ carSvg False slate ]
            , div [ class "drive-stall" ] [ carSvg False mint ]
            , div [ class "drive-stall target" ] [ span [] [ text "P" ] ]
            , div [ class "drive-stall" ] [ carSvg False sky ]
            , div [ class "drive-stall" ] []
            ]
        , div [ id curbId, class "drive-curb" ] []
        , p [ class "drive-end" ]
            [ text
                (if model.car == Parked then
                    "Nicely parked. Scroll up to take it out again."

                 else
                    "The free space is in the middle."
                )
            ]
        ]


{-| From the top of the lot to the top of a car standing in a space: the
lot's border and padding, and the gap above a car centred in its space.
-}
lotInset : Float
lotInset =
    4 + 70 + 3


viewHud : Model -> Html Msg
viewHud model =
    let
        ( label, tone ) =
            case model.car of
                AtStart ->
                    ( "Waiting at the start", "idle" )

                Parked ->
                    ( "Parked", "done" )

                Following ->
                    if reversing model then
                        ( "Reversing", "reverse" )

                    else
                        ( "Following you", "go" )

        done : Float
        done =
            progress model
    in
    div [ class ("drive-hud " ++ tone) ]
        [ div [ class "drive-hud-status" ] [ span [ class "dot" ] [], text label ]
        , div [ class "drive-hud-track" ]
            [ div [ class "fill", style "width" (String.fromFloat (done * 100) ++ "%") ] []
            , div [ class "marker", style "left" (String.fromFloat (done * 100) ++ "%") ] []
            ]
        , div [ class "drive-hud-row" ]
            [ span [] [ text (String.fromFloat (toFloat (round (done * roadLength / 100)) / 10) ++ " km") ]
            , span [ class "drive-hud-lights" ]
                [ span [ classList [ ( "lamp head", True ), ( "on", driving model ) ] ] []
                , span [ classList [ ( "lamp rear", True ), ( "on", reversing model ) ] ] []
                ]
            , span [] [ text (String.fromFloat (roadLength / 1000) ++ " km") ]
            ]
        ]


viewCar : Model -> List (Html.Attribute Msg) -> Html Msg
viewCar model attributes =
    div
        ([ id carId
         , classList
            [ ( "drive-car", True )
            , ( "reversing", reversing model )
            , ( "driving", driving model )
            , ( "moving", model.moving && model.car == Following )
            ]
         ]
            ++ attributes
        )
        [ div [ class "beam rear" ] []
        , div [ class "beam front" ] []
        , div [ class "puffs" ] [ span [] [], span [] [], span [] [] ]
        , carSvg (model.moving && model.car == Following) cherry
        ]



-- CAR


type alias Paint =
    { key : String
    , body : String
    , shade : String
    }


cherry : Paint
cherry =
    { key = "cherry", body = "#ef4444", shade = "#c62f36" }


slate : Paint
slate =
    { key = "slate", body = "#94a3b8", shade = "#728197" }


mint : Paint
mint =
    { key = "mint", body = "#5eead4", shade = "#2fc4ad" }


sky : Paint
sky =
    { key = "sky", body = "#7cc0ff", shade = "#4f9be6" }


ink : String
ink =
    "#2b2d42"


{-| A small rounded city car seen from above, front facing down the road,
drawn like a cartoon: flat colours and a thick outline. While `boiling`, the
outline wobbles a little, like hand-drawn frames.
-}
carSvg : Bool -> Paint -> Html msg
carSvg boiling paint =
    let
        filterId : String
        filterId =
            "boil-" ++ paint.key

        outlined : List (Svg.Attribute msg) -> List (Svg.Attribute msg)
        outlined attributes =
            SA.stroke ink :: SA.strokeWidth "2.2" :: SA.strokeLinejoin "round" :: attributes
    in
    Svg.svg
        [ SA.viewBox "-4 -4 76 124"
        , SA.width (String.fromFloat (carWidth + 8))
        , SA.height (String.fromFloat (carHeight + 8))
        , SA.class "car-svg"
        ]
        [ Svg.defs []
            [ Svg.filter [ SA.id filterId ]
                [ Svg.feTurbulence [ SA.type_ "fractalNoise", SA.baseFrequency "0.06", SA.numOctaves "1", SA.seed "1", SA.result "noise" ]
                    [ Svg.animate [ SA.attributeName "seed", SA.values "1;2;3", SA.dur "0.36s", SA.calcMode "discrete", SA.repeatCount "indefinite" ] [] ]
                , Svg.feDisplacementMap [ SA.in_ "SourceGraphic", SA.in2 "noise", SA.scale "2.2" ] []
                ]
            ]
        , Svg.g
            (if boiling then
                [ SA.filter ("url(#" ++ filterId ++ ")") ]

             else
                []
            )
            [ -- Wheels
              wheel 1 20
            , wheel 61 20
            , wheel 1 80
            , wheel 61 80

            -- Mirrors, under the body
            , Svg.ellipse (outlined [ SA.cx "2", SA.cy "80", SA.rx "3.5", SA.ry "2.6", SA.fill paint.body ]) []
            , Svg.ellipse (outlined [ SA.cx "66", SA.cy "80", SA.rx "3.5", SA.ry "2.6", SA.fill paint.body ]) []

            -- Body, with a flat shadow down its right side and a flat shine
            , Svg.rect (outlined [ SA.x "4", SA.y "3", SA.width "60", SA.height "110", SA.rx "28", SA.fill paint.body ]) []
            , Svg.path [ SA.d "M50 8 Q62 18 62 40 L62 80 Q62 102 50 108 Q56 96 56 80 L56 40 Q56 20 50 8 Z", SA.fill paint.shade ] []
            , Svg.path [ SA.d "M12 30 Q12 16 22 10", SA.fill "none", SA.stroke "white", SA.strokeWidth "3", SA.strokeLinecap "round" ] []
            , Svg.circle [ SA.cx "11", SA.cy "37", SA.r "1.8", SA.fill "white" ] []

            -- Rear: bumper, engine lid, tail lights
            , Svg.rect (outlined [ SA.x "19", SA.y "0.5", SA.width "30", SA.height "4", SA.rx "2", SA.fill "#e5e7eb" ]) []
            , Svg.rect [ SA.x "22", SA.y "10", SA.width "24", SA.height "12", SA.rx "5", SA.fill "none", SA.stroke ink, SA.strokeWidth "1.4" ] []
            , louvre 14
            , louvre 18
            , Svg.rect (outlined [ SA.class "tail", SA.x "9", SA.y "9", SA.width "8", SA.height "6", SA.rx "3" ]) []
            , Svg.rect (outlined [ SA.class "tail", SA.x "51", SA.y "9", SA.width "8", SA.height "6", SA.rx "3" ]) []

            -- Rear window, canvas roof, windscreen with a glint
            , Svg.path (outlined [ SA.d "M15 30 Q34 24 53 30 L51 38 Q34 34 17 38 Z", SA.fill "#a5dcff" ]) []
            , Svg.rect (outlined [ SA.x "19", SA.y "40", SA.width "30", SA.height "36", SA.rx "7", SA.fill "#4b4453" ]) []
            , fold 49
            , fold 57
            , fold 65
            , Svg.path (outlined [ SA.d "M15 79 Q34 73 53 79 L56 92 Q34 86 12 92 Z", SA.fill "#a5dcff" ]) []
            , Svg.path [ SA.d "M21 81 L17 88", SA.stroke "white", SA.strokeWidth "2.4", SA.strokeLinecap "round" ] []
            , Svg.path [ SA.d "M26 79.5 L23.5 84", SA.stroke "white", SA.strokeWidth "2", SA.strokeLinecap "round" ] []

            -- Front: smile of chrome, headlights, bumper
            , Svg.path [ SA.d "M27 104 Q34 108 41 104", SA.fill "none", SA.stroke ink, SA.strokeWidth "1.8", SA.strokeLinecap "round" ] []
            , Svg.circle (outlined [ SA.class "head", SA.cx "15", SA.cy "101", SA.r "6", SA.fill "#fff7c2" ]) []
            , Svg.circle (outlined [ SA.class "head", SA.cx "53", SA.cy "101", SA.r "6", SA.fill "#fff7c2" ]) []
            , Svg.circle [ SA.cx "13", SA.cy "99", SA.r "1.6", SA.fill "white" ] []
            , Svg.circle [ SA.cx "51", SA.cy "99", SA.r "1.6", SA.fill "white" ] []
            , Svg.rect (outlined [ SA.x "19", SA.y "111", SA.width "30", SA.height "4", SA.rx "2", SA.fill "#e5e7eb" ]) []
            ]
        ]


wheel : Float -> Float -> Svg msg
wheel x y =
    Svg.rect
        [ SA.x (String.fromFloat (x - 1.5))
        , SA.y (String.fromFloat y)
        , SA.width "9"
        , SA.height "17"
        , SA.rx "4"
        , SA.fill ink
        ]
        []


louvre : Float -> Svg msg
louvre y =
    Svg.path
        [ SA.d ("M27 " ++ String.fromFloat y ++ " L41 " ++ String.fromFloat y)
        , SA.stroke ink
        , SA.strokeWidth "1.4"
        , SA.strokeLinecap "round"
        ]
        []


fold : Float -> Svg msg
fold y =
    Svg.path
        [ SA.d ("M22 " ++ String.fromFloat y ++ " Q34 " ++ String.fromFloat (y + 2.5) ++ " 46 " ++ String.fromFloat y)
        , SA.fill "none"
        , SA.stroke "#7a7086"
        , SA.strokeWidth "1.4"
        , SA.strokeLinecap "round"
        ]
        []
