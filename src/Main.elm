module Main exposing (main, view)

import Html exposing (Html)


main : Html Never
main =
    view


view : Html msg
view =
    Html.main_ [] [ Html.h1 [] [ Html.text "Hello, World!" ] ]
