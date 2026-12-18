module ReviewConfig exposing (config)

{-| elm-review configuration. It is deliberately strict: every rule here is an
error, and CI fails on any of them. Do not disable a rule to make a change pass;
fix the code instead. If a rule truly must be relaxed, do it here with a comment
explaining why, never with an ignore in the source.

@docs config

-}

import Docs.NoMissing exposing (allModules, everything)
import Docs.ReviewAtDocs
import Docs.ReviewLinksAndSections
import NoConfusingPrefixOperator
import NoDebug.Log
import NoDebug.TodoOrToString
import NoDeprecated
import NoExposingEverything
import NoImportingEverything
import NoMissingTypeAnnotation
import NoMissingTypeAnnotationInLetIn
import NoMissingTypeExpose
import NoPrematureLetComputation
import NoRedundantlyQualifiedType
import NoSimpleLetBody
import NoUnnecessaryTrailingUnderscore
import NoUnoptimizedRecursion
import NoUnused.CustomTypeConstructorArgs
import NoUnused.CustomTypeConstructors
import NoUnused.Dependencies
import NoUnused.Exports
import NoUnused.Modules
import NoUnused.Parameters
import NoUnused.Patterns
import NoUnused.Variables
import Review.Rule exposing (Rule)
import Simplify


{-| All rules, applied to `src/` and `tests/`.
-}
config : List Rule
config =
    [ -- Documentation
      Docs.NoMissing.rule
        { document = everything
        , from = allModules
        }
        |> Review.Rule.ignoreErrorsForDirectories [ "tests/" ]
    , Docs.ReviewAtDocs.rule
    , Docs.ReviewLinksAndSections.rule

    -- Common
    , NoConfusingPrefixOperator.rule
    , NoDeprecated.rule NoDeprecated.defaults
    , NoExposingEverything.rule
    , NoImportingEverything.rule []
    , NoMissingTypeAnnotation.rule
    , NoMissingTypeAnnotationInLetIn.rule
    , NoMissingTypeExpose.rule
    , NoPrematureLetComputation.rule

    -- Code style
    , NoRedundantlyQualifiedType.rule
    , NoSimpleLetBody.rule
    , NoUnnecessaryTrailingUnderscore.rule

    -- Debug
    , NoDebug.Log.rule
    , NoDebug.TodoOrToString.rule

    -- Performance
    , NoUnoptimizedRecursion.rule (NoUnoptimizedRecursion.optOutWithComment "IGNORE TCO")

    -- Unused code
    , NoUnused.CustomTypeConstructors.rule []
    , NoUnused.CustomTypeConstructorArgs.rule
    , NoUnused.Dependencies.rule
    , NoUnused.Exports.rule
    , NoUnused.Modules.rule
    , NoUnused.Parameters.rule
    , NoUnused.Patterns.rule
    , NoUnused.Variables.rule

    -- Simplification
    , Simplify.rule Simplify.defaults
    ]
