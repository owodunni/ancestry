module View.RelativeChoices exposing (childWithNobodyElseKnown, halfSiblingRelatives, otherPartners, parentOfOnlyThem, peopleIn, withPartners)

import Document exposing (Relative(..))
import Tree exposing (Family, Person, PersonId, Tree)


{-| Siblings sharing their one known parent need not share the other.
-}
parentOfOnlyThem : Tree -> Person -> List ( String, String, Relative )
parentOfOnlyThem tree p =
    case Tree.birthFamily p.id tree |> Maybe.map (\family -> ( family.partners, family.children )) of
        Just ( [ _ ], _ :: _ :: _ ) ->
            [ ( "parent-of-only-them", "Parent of " ++ Tree.fullName p ++ " only", ParentOfOnlyThem ) ]

        _ ->
            []


{-| With one parent known, any sibling may be a half sibling already, so
half siblings are told apart only once both parents are known.
-}
halfSiblingRelatives : Tree -> Person -> List ( String, String, Relative )
halfSiblingRelatives tree p =
    case peopleIn tree (Tree.parentsOf p.id tree) of
        (_ :: _ :: _) as parents ->
            List.map (\parent -> ( "half-sibling-" ++ parent.id, "Half sibling through " ++ Tree.fullName parent, HalfSibling parent.id )) parents

        _ ->
            []


childWithNobodyElseKnown : Tree -> Person -> List ( String, String, Relative )
childWithNobodyElseKnown tree p =
    case Tree.familiesOf p.id tree of
        [] ->
            [ ( "child", "Child", Child Nothing ) ]

        families ->
            let
                headsAFamilyAlone : Bool
                headsAFamilyAlone =
                    List.any (\family -> family.partners == [ p.id ]) families
            in
            if headsAFamilyAlone then
                []

            else
                [ ( "child", "Child with someone unknown", Child Nothing ) ]


peopleIn : Tree -> List PersonId -> List Person
peopleIn tree =
    List.filterMap (\id -> Tree.person id tree)


otherPartners : Tree -> Person -> Family -> List Person
otherPartners tree p family =
    peopleIn tree (List.filter ((/=) p.id) family.partners)


withPartners : List Person -> String
withPartners partners =
    if List.isEmpty partners then
        ""

    else
        " with " ++ String.join " and " (List.map Tree.fullName partners)
