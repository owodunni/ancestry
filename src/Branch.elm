module Branch exposing (Branch(..), Toggle, hideAll, toggles, withoutThoseHiding)

{-| Parts of the tree that can be hidden to make room for the rest: the
family someone came from, or a couple's descendants.
-}

import Dict exposing (Dict)
import Layout exposing (Box)
import Set exposing (Set)
import Tree exposing (Family, FamilyId, Person, PersonId, Tree)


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
                    |> cutOff (Set.remove id (Tree.ancestorsOf id tree)) id tree

        DescendantsOf familyId ->
            case List.filter (\family -> family.id == familyId) tree.families |> List.head of
                Just family ->
                    case ( family.partners, family.children ) of
                        ( partner :: _, _ :: _ ) ->
                            cutOff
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
cutOff : Set PersonId -> PersonId -> Tree -> Tree -> Tree
cutOff hidden staying before cut =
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


type alias Toggle =
    { branch : Branch
    , hidden : Bool
    , name : String
    , x : Float
    , y : Float
    }


{-| One above each partner with parents, and one below each couple with
children: siblings without a family of their own have nobody to keep.
-}
toggles : { whole : Tree, hidden : List Branch, boxes : Dict PersonId Box } -> List Toggle
toggles { whole, hidden, boxes } =
    let
        partners : Set PersonId
        partners =
            whole.families |> List.concatMap .partners |> Set.fromList

        isShown : PersonId -> Bool
        isShown id =
            Dict.member id boxes

        toggle : Branch -> List PersonId -> String -> ( Float, Float ) -> Maybe Toggle
        toggle branch beyond name ( x, y ) =
            if List.member branch hidden then
                Just { branch = branch, hidden = True, name = name, x = x, y = y }

            else if List.any isShown beyond then
                Just { branch = branch, hidden = False, name = name, x = x, y = y }

            else
                Nothing

        namesOf : List PersonId -> String
        namesOf =
            List.filterMap (\id -> Dict.get id whole.people) >> List.map givenOrSurname >> String.join " and "

        aboveChild : Family -> PersonId -> Maybe Toggle
        aboveChild family child =
            if Set.member child partners && not (List.isEmpty family.partners) then
                Dict.get child boxes
                    |> Maybe.andThen (\box -> toggle (AncestorsOf child) family.partners (namesOf [ child ]) ( box.x + box.width / 2, box.y ))

            else
                Nothing

        belowPartners : Family -> Maybe Toggle
        belowPartners family =
            if List.isEmpty family.children then
                Nothing

            else
                Layout.descentStart boxes family
                    |> Maybe.andThen (toggle (DescendantsOf family.id) family.children (namesOf family.partners))
    in
    List.concatMap (\family -> List.filterMap identity (belowPartners family :: List.map (aboveChild family) family.children)) whole.families


givenOrSurname : Person -> String
givenOrSurname p =
    Tree.firstKnown [ Tree.trimmedUnlessBlank p.given, Tree.trimmedUnlessBlank p.surname ]
        |> Maybe.withDefault "someone unnamed"
