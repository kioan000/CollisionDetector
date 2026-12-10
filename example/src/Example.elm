module Example exposing (main)

import Browser exposing (Document, UrlRequest)
import Browser.Navigation as Navigation
import Demo.Dodge as Dodge
import Demo.Drag as Drag
import Demo.Drive as Drive
import Demo.Orbits as Orbits
import Demo.Scroll as Scroll
import Html exposing (Html, a, code, div, header, input, label, main_, nav, p, span, strong, text)
import Html.Attributes exposing (checked, class, classList, href, type_)
import Html.Events exposing (onCheck)
import Url exposing (Url)


type Tab
    = OrbitsTab
    | DragTab
    | DodgeTab
    | ScrollTab
    | DriveTab


tabs : List Tab
tabs =
    [ OrbitsTab, DragTab, DodgeTab, ScrollTab, DriveTab ]


type Page
    = OrbitsPage Orbits.Model
    | DragPage Drag.Model
    | DodgePage Dodge.Model
    | ScrollPage Scroll.Model
    | DrivePage Drive.Model


type alias Model =
    { page : Page
    , debug : Bool
    , key : Navigation.Key
    }


type Msg
    = UrlChanged Url
    | LinkClicked UrlRequest
    | SetDebug Bool
    | OrbitsMsg Orbits.Msg
    | DragMsg Drag.Msg
    | DodgeMsg Dodge.Msg
    | ScrollMsg Scroll.Msg
    | DriveMsg Drive.Msg


init : () -> Url -> Navigation.Key -> ( Model, Cmd Msg )
init _ url key =
    let
        ( page, cmd ) =
            initPage (tabFromUrl url)
    in
    ( { page = page, debug = False, key = key }, cmd )


{-| Each demo has its own address, such as `#drive`. The address lives in the
fragment, so a static host such as GitHub Pages serves the same page for all
of them.
-}
slug : Tab -> String
slug tab =
    case tab of
        OrbitsTab ->
            "orbits"

        DragTab ->
            "drag"

        DodgeTab ->
            "meteors"

        ScrollTab ->
            "scroll"

        DriveTab ->
            "drive"


{-| The demo an address points to. Any other address opens the first one.
-}
tabFromUrl : Url -> Tab
tabFromUrl url =
    tabs
        |> List.filter (\tab -> url.fragment == Just (slug tab))
        |> List.head
        |> Maybe.withDefault OrbitsTab


{-| Each demo starts with a new detector, so switching tabs never leaves the
previous demo's elements tracked.
-}
initPage : Tab -> ( Page, Cmd Msg )
initPage tab =
    case tab of
        OrbitsTab ->
            Orbits.init |> wrap OrbitsPage OrbitsMsg

        DragTab ->
            Drag.init |> wrap DragPage DragMsg

        DodgeTab ->
            Dodge.init |> wrap DodgePage DodgeMsg

        ScrollTab ->
            Scroll.init |> wrap ScrollPage ScrollMsg

        DriveTab ->
            Drive.init |> wrap DrivePage DriveMsg


wrap : (model -> Page) -> (msg -> Msg) -> ( model, Cmd msg ) -> ( Page, Cmd Msg )
wrap toPage toMsg ( model, cmd ) =
    ( toPage model, Cmd.map toMsg cmd )


tabOf : Page -> Tab
tabOf page =
    case page of
        OrbitsPage _ ->
            OrbitsTab

        DragPage _ ->
            DragTab

        DodgePage _ ->
            DodgeTab

        ScrollPage _ ->
            ScrollTab

        DrivePage _ ->
            DriveTab


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model.page ) of
        ( LinkClicked (Browser.Internal url), _ ) ->
            ( model, Navigation.pushUrl model.key (Url.toString url) )

        ( LinkClicked (Browser.External href), _ ) ->
            ( model, Navigation.load href )

        ( UrlChanged url, _ ) ->
            let
                tab : Tab
                tab =
                    tabFromUrl url
            in
            if tab == tabOf model.page then
                ( model, Cmd.none )

            else
                let
                    ( page, cmd ) =
                        initPage tab
                in
                ( { model | page = page }, cmd )

        ( SetDebug debug, _ ) ->
            ( { model | debug = debug }, Cmd.none )

        ( OrbitsMsg subMsg, OrbitsPage sub ) ->
            Orbits.update subMsg sub |> wrap OrbitsPage OrbitsMsg |> withPage model

        ( DragMsg subMsg, DragPage sub ) ->
            Drag.update subMsg sub |> wrap DragPage DragMsg |> withPage model

        ( DodgeMsg subMsg, DodgePage sub ) ->
            Dodge.update subMsg sub |> wrap DodgePage DodgeMsg |> withPage model

        ( ScrollMsg subMsg, ScrollPage sub ) ->
            Scroll.update subMsg sub |> wrap ScrollPage ScrollMsg |> withPage model

        ( DriveMsg subMsg, DrivePage sub ) ->
            Drive.update subMsg sub |> wrap DrivePage DriveMsg |> withPage model

        _ ->
            -- A message from a demo that is no longer on screen.
            ( model, Cmd.none )


withPage : Model -> ( Page, Cmd Msg ) -> ( Model, Cmd Msg )
withPage model ( page, cmd ) =
    ( { model | page = page }, cmd )


subscriptions : Model -> Sub Msg
subscriptions model =
    case model.page of
        OrbitsPage sub ->
            Orbits.subscriptions sub |> Sub.map OrbitsMsg

        DragPage sub ->
            Drag.subscriptions sub |> Sub.map DragMsg

        DodgePage sub ->
            Dodge.subscriptions sub |> Sub.map DodgeMsg

        ScrollPage _ ->
            Sub.none

        DrivePage sub ->
            Drive.subscriptions sub |> Sub.map DriveMsg



-- VIEW


type alias TabInfo =
    { label : String
    , summary : String
    , api : List String
    }


info : Tab -> TabInfo
info tab =
    case tab of
        OrbitsTab ->
            { label = "Orbits"
            , summary = "CSS animations move every body. The detector reads their positions from the DOM on each animation frame, and a body flashes when its box touches another one."
            , api = [ "tickOnAnimationFrame", "withCollisionEvent" ]
            }

        DragTab ->
            { label = "Drag & drop"
            , summary = "Drag the card onto a tray. The tray under the card lights up, and dropping the card files it there."
            , api = [ "tickOnAnimationFrame", "addCollidable" ]
            }

        DodgeTab ->
            { label = "Meteor shower"
            , summary = "Steer the ship with the arrow keys and avoid the meteors. Touching one costs a life."
            , api = [ "tickOnAnimationFrame", "withCollisionEvent" ]
            }

        ScrollTab ->
            { label = "Scroll sensor"
            , summary = "Scroll the article. The scroll events run the checks, and the chapter under the sensor line becomes the active one."
            , api = [ "tickEvent", "withCollisionEvent" ]
            }

        DriveTab ->
            { label = "Drive"
            , summary = "Scroll down the road. The car starts to follow you when it touches the middle of the view, reverses with its lights on when you scroll up, and stops at the start line or in the parking space."
            , api = [ "tickEvent", "withCollisionEvent" ]
            }


view : Model -> Document Msg
view model =
    let
        current : Tab
        current =
            tabOf model.page

        currentInfo : TabInfo
        currentInfo =
            info current
    in
    { title = "CollisionDetector · " ++ currentInfo.label
    , body =
        [ div [ class "app" ]
            [ header [ class "topbar" ]
                [ div [ class "brand" ]
                    [ span [ class "logo" ] [ span [] [], span [] [] ]
                    , div []
                        [ strong [] [ text "CollisionDetector" ]
                        , span [ class "muted" ] [ text "DOM collision detection for Elm" ]
                        ]
                    ]
                , nav [ class "tabs" ] (List.map (viewTab current) tabs)
                , div [ class "topbar-end" ]
                    [ label [ class "switch" ]
                        [ input [ type_ "checkbox", checked model.debug, onCheck SetDebug ] []
                        , span [ class "switch-track" ] []
                        , text "Bounding boxes"
                        ]
                    , a [ class "repo", href "https://github.com/kioan000/CollisionDetector" ] [ text "GitHub" ]
                    ]
                ]
            , div [ class "intro" ]
                [ p [] [ text currentInfo.summary ]
                , div [ class "api" ] (List.map (\name -> code [] [ text name ]) currentInfo.api)
                ]
            , main_ [] [ viewPage model ]
            ]
        ]
    }


viewTab : Tab -> Tab -> Html Msg
viewTab current tab =
    a
        [ classList [ ( "tab", True ), ( "active", tab == current ) ]
        , href ("#" ++ slug tab)
        ]
        [ text (info tab).label ]


viewPage : Model -> Html Msg
viewPage model =
    case model.page of
        OrbitsPage sub ->
            Orbits.view model.debug sub |> Html.map OrbitsMsg

        DragPage sub ->
            Drag.view model.debug sub |> Html.map DragMsg

        DodgePage sub ->
            Dodge.view model.debug sub |> Html.map DodgeMsg

        ScrollPage sub ->
            Scroll.view model.debug sub |> Html.map ScrollMsg

        DrivePage sub ->
            Drive.view model.debug sub |> Html.map DriveMsg


main : Program () Model Msg
main =
    Browser.application
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        , onUrlRequest = LinkClicked
        , onUrlChange = UrlChanged
        }
