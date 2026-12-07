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
        -- Utility modules kept on purpose, or also used by the example in example/,
        -- even with exports the library itself does not use.
        |> Rule.ignoreErrorsForFiles
            [ "src/Utils/Render.elm"
            , "src/Utils/Update.elm"
            , "src/Utils/Maybe.elm"
            ]
    , NoUnused.Modules.rule
        -- Utility module kept on purpose even if not imported yet.
        |> Rule.ignoreErrorsForFiles [ "src/Utils/Maybe.elm" ]
    , NoUnused.Variables.rule
    ]
