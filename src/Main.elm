module Main exposing (main, greeting, view)

{-| Entry point of the Ancestry website.

@docs main, greeting, view

-}

import Html exposing (Html)
import Html.Attributes


{-| The program. Renders a static page.
-}
main : Html Never
main =
    view


{-| The text shown as the page heading.
-}
greeting : String
greeting =
    "Hello, World!"


{-| The whole page.
-}
view : Html msg
view =
    Html.main_ []
        [ Html.h1 [ Html.Attributes.attribute "data-testid" "greeting" ]
            [ Html.text greeting ]
        ]
