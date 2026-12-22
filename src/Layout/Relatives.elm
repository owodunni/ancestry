module Layout.Relatives exposing (Relatives, arePartners, inTree, indexBy, lookup, partnerGroups, related)

import Dict exposing (Dict)
import Tree exposing (Family, PersonId, Tree)


type alias Relatives =
    { partners : Dict PersonId (List PersonId)
    , siblings : Dict PersonId (List PersonId)
    }


inTree : Tree -> Relatives
inTree tree =
    { partners = indexBy .partners .partners tree
    , siblings = indexBy .children .children tree
    }


arePartners : Relatives -> PersonId -> PersonId -> Bool
arePartners links =
    related links.partners


related : Dict PersonId (List PersonId) -> PersonId -> PersonId -> Bool
related dict a b =
    List.member b (lookup dict a)


partnerGroups : Relatives -> List PersonId -> List (List PersonId)
partnerGroups links row =
    List.foldl
        (\id groups ->
            case groups of
                group :: rest ->
                    if List.any (arePartners links id) group then
                        (group ++ [ id ]) :: rest

                    else
                        [ id ] :: groups

                [] ->
                    [ [ id ] ]
        )
        []
        row
        |> List.reverse


indexBy : (Family -> List PersonId) -> (Family -> List a) -> Tree -> Dict PersonId (List a)
indexBy keys values tree =
    List.foldl
        (\family acc -> List.foldl (\key -> Dict.update key (\old -> Just (values family ++ Maybe.withDefault [] old))) acc (keys family))
        Dict.empty
        tree.families


lookup : Dict PersonId (List a) -> PersonId -> List a
lookup dict id =
    Dict.get id dict |> Maybe.withDefault []
