module Main exposing (greeting, main, view)

import Html exposing (Html)
import Html.Attributes


main : Html Never
main =
    view


greeting : String
greeting =
    "Hello, World!"


view : Html msg
view =
    Html.main_ []
        [ Html.h1 [ Html.Attributes.attribute "data-testid" "greeting" ]
            [ Html.text greeting ]
        ]
