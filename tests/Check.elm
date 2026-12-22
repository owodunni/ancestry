module Check exposing (chartToView, wellFormed)

import Camera exposing (Camera, Point)
import Dict
import Set
import Tree exposing (Family, PersonId, Tree)


chartToView : Camera -> Point -> Point
chartToView camera point =
    { x = camera.x + point.x * camera.zoom
    , y = camera.y + point.y * camera.zoom
    }


wellFormed : Tree -> Bool
wellFormed tree =
    let
        members : List PersonId
        members =
            List.concatMap (\family -> family.partners ++ family.children) tree.families

        children : List PersonId
        children =
            List.concatMap .children tree.families

        distinctPartners : Family -> Bool
        distinctPartners family =
            Set.size (Set.fromList family.partners) == List.length family.partners
    in
    List.all (\id -> Dict.member id tree.people) members
        && (Set.size (Set.fromList children) == List.length children)
        && List.all distinctPartners tree.families
        && (Tree.tangles tree == { marriedInOwnLine = Set.empty, inLoops = Set.empty })
