module Layout.Generations exposing (generationOf, generations)

import Dict exposing (Dict)
import Tree exposing (PersonId, Tree)


generations : Tree -> Dict PersonId Int
generations tree =
    let
        earliest : Int
        earliest =
            Dict.values tree.people |> List.filterMap Tree.birthYear |> List.minimum |> Maybe.withDefault 0

        byBirth : Dict PersonId Int
        byBirth =
            Dict.map (\_ p -> Tree.birthYear p |> Maybe.map (\year -> (year - earliest) // typicalYearsBetweenParentAndChild) |> Maybe.withDefault 0) tree.people

        gens : Dict PersonId Int
        gens =
            relax (2 * Dict.size tree.people + 2) tree byBirth

        top : Int
        top =
            Dict.values gens |> List.minimum |> Maybe.withDefault 0
    in
    Dict.map (\_ generation -> generation - top) gens


typicalYearsBetweenParentAndChild : Int
typicalYearsBetweenParentAndChild =
    30


relax : Int -> Tree -> Dict PersonId Int -> Dict PersonId Int
relax fuel tree gens =
    let
        next : Dict PersonId Int
        next =
            gens |> pushDown tree |> pullParents tree
    in
    if fuel <= 0 || next == gens then
        next

    else
        relax (fuel - 1) tree next


generationOf : Dict PersonId Int -> PersonId -> Int
generationOf gens id =
    Dict.get id gens |> Maybe.withDefault 0


lowerToAtLeast : Int -> PersonId -> Dict PersonId Int -> Dict PersonId Int
lowerToAtLeast generation id =
    Dict.update id (Maybe.map (max generation))


pushDown : Tree -> Dict PersonId Int -> Dict PersonId Int
pushDown tree gens =
    List.foldl
        (\family acc ->
            case family.partners |> List.map (generationOf acc) |> List.maximum of
                Just generation ->
                    family.children
                        |> List.foldl (lowerToAtLeast (generation + 1)) (List.foldl (lowerToAtLeast generation) acc family.partners)

                Nothing ->
                    acc
        )
        gens
        tree.families


pullParents : Tree -> Dict PersonId Int -> Dict PersonId Int
pullParents tree gens =
    let
        highestChild : Dict PersonId Int
        highestChild =
            List.foldl
                (\family acc ->
                    case family.children |> List.filterMap (\c -> Dict.get c gens) |> List.minimum of
                        Just highest ->
                            List.foldl (\p -> Dict.update p (Just << min highest << Maybe.withDefault highest)) acc family.partners

                        Nothing ->
                            acc
                )
                Dict.empty
                tree.families
    in
    Dict.foldl (\id highest -> lowerToAtLeast (highest - 1) id) gens highestChild
