module NameSearch exposing (Search, matching, startingWith)

import Tree exposing (Person)


type alias Search =
    { typedName : String
    , highlightedSuggestion : Int
    }


startingWith : String -> Search
startingWith typedName =
    { typedName = typedName, highlightedSuggestion = 0 }


matching : String -> List Person -> List Person
matching typed people =
    case words typed of
        [] ->
            []

        typedWords ->
            people
                |> List.filter
                    (\p ->
                        let
                            names : List String
                            names =
                                words (String.join " " [ p.given, p.surname, p.birthSurname ])
                        in
                        List.all (\typedWord -> List.any (String.startsWith typedWord) names) typedWords
                    )
                |> List.sortBy (\p -> ( p.surname, p.given, Maybe.withDefault 0 (Tree.birthYear p) ))


words : String -> List String
words =
    String.toLower >> String.words >> List.filter (not << String.isEmpty)
