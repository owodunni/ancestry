module Branch exposing (Branch(..), hideAll, withoutThoseHiding)

{-| Parts of the tree that can be hidden to make room for the rest: the
family someone came from, or a couple's descendants.
-}

import Dict
import Set exposing (Set)
import Tree exposing (FamilyId, PersonId, Tree)


type Branch
    = AncestorsOf PersonId
    | DescendantsOf FamilyId


{-| In the order they were hidden: each hides what is cut off from the part of
the tree still shown at the time.
-}
hideAll : List Branch -> Tree -> Tree
hideAll branches tree =
    List.foldl hide tree branches


hide : Branch -> Tree -> Tree
hide branch tree =
    case branch of
        AncestorsOf id ->
            if List.isEmpty (Tree.parentsOf id tree) then
                tree

            else
                { tree | families = List.map (\family -> { family | children = List.filter ((/=) id) family.children }) tree.families }
                    |> hideWithThoseOnlyTheyJoin (Set.remove id (Tree.ancestorsOf id tree)) id tree

        DescendantsOf familyId ->
            case List.filter (\family -> family.id == familyId) tree.families |> List.head of
                Just family ->
                    case ( family.partners, family.children ) of
                        ( partner :: _, _ :: _ ) ->
                            hideWithThoseOnlyTheyJoin
                                (List.foldl (\child -> Set.union (Tree.descendantsOf child tree)) Set.empty family.children
                                    |> (\descendants -> List.foldl Set.remove descendants family.partners)
                                )
                                partner
                                tree
                                tree

                        _ ->
                            tree

                Nothing ->
                    tree


{-| Hides these people, and everyone only they joined to the one who stays.
-}
hideWithThoseOnlyTheyJoin : Set PersonId -> PersonId -> Tree -> Tree -> Tree
hideWithThoseOnlyTheyJoin hidden staying before cut =
    let
        remaining : Tree
        remaining =
            Tree.keepOnly (\id -> not (Set.member id hidden)) cut

        lost : Set PersonId
        lost =
            Set.diff (Tree.relativesOf staying before) (Tree.relativesOf staying remaining)
    in
    Tree.keepOnly (\id -> not (Set.member id lost)) remaining


withoutThoseHiding : PersonId -> Tree -> List Branch -> List Branch
withoutThoseHiding id tree =
    List.foldl
        (\branch kept ->
            if Dict.member id (hideAll (kept ++ [ branch ]) tree).people then
                kept ++ [ branch ]

            else
                kept
        )
        []
