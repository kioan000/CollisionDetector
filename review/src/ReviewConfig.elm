module ReviewConfig exposing (config)

{-| Do not rename the ReviewConfig module or the config function, because
`elm-review` will look for these.

To add packages that contain rules, add them to this review project using

    `elm install author/packagename`

when inside the directory containing this file.

-}

import NoExposingEverything
import NoImportingEverything
import NoMissingTypeAnnotation
import NoUnused.CustomTypeConstructors
import NoUnused.Dependencies
import NoUnused.Exports
import NoUnused.Modules
import NoUnused.Variables
import Review.Rule as Rule exposing (Rule)


config : List Rule
config =
    [ NoExposingEverything.rule
    , NoImportingEverything.rule
        [ "Html"
        , "Html.Attributes"
        , "Html.Events"
        ]
    , NoMissingTypeAnnotation.rule
    , NoUnused.CustomTypeConstructors.rule []
    , NoUnused.Dependencies.rule
    , NoUnused.Exports.rule
        -- These modules are the public API of the library: their exports are
        -- meant to be used by consumers, not necessarily inside this repo.
        |> Rule.ignoreErrorsForFiles
            [ "src/CollisionDetector.elm"
            , "src/Collidable.elm"
            , "src/Collidable/BoundingBox.elm"
            , "src/Collidable/Point.elm"
            , "src/Utils/Update.elm"
            , "src/Utils/Maybe.elm"
            ]
    , NoUnused.Modules.rule
        -- Utility module kept on purpose even if not imported yet.
        |> Rule.ignoreErrorsForFiles [ "src/Utils/Maybe.elm" ]
    , NoUnused.Variables.rule
    ]
