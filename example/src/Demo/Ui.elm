module Demo.Ui exposing (debugLayer)

import CollisionDetector exposing (CollisionDetector)
import Html exposing (Html, div, text)
import Html.Attributes exposing (class)


{-| Draw the bounding boxes the detector holds for the given elements.
-}
debugLayer : Bool -> List String -> CollisionDetector msg -> Html msg
debugLayer enabled ids detector =
    if enabled then
        div [ class "debug-layer" ]
            (List.map (\id -> CollisionDetector.viewBoundingBox id detector) ids)

    else
        text ""
