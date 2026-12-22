module Chart.BranchToggle exposing (Toggle, all, view)

import Branch exposing (Branch(..))
import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Layout exposing (Layout)
import Layout.Lines as Lines
import Set exposing (Set)
import Svg
import Svg.Attributes as SvgAttr
import Tree exposing (Family, Person, PersonId, Tree)
import Ui exposing (px)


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
all : { whole : Tree, hidden : List Branch, layout : Layout } -> List Toggle
all { whole, hidden, layout } =
    let
        partners : Set PersonId
        partners =
            whole.families |> List.concatMap .partners |> Set.fromList

        isShown : PersonId -> Bool
        isShown id =
            Dict.member id layout.boxes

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
                Dict.get child layout.boxes
                    |> Maybe.andThen (\box -> toggle (AncestorsOf child) family.partners (namesOf [ child ]) ( box.x + box.width / 2, box.y ))

            else
                Nothing

        belowPartners : Family -> Maybe Toggle
        belowPartners family =
            if List.isEmpty family.children then
                Nothing

            else
                Lines.lineToChildrenStart layout family
                    |> Maybe.andThen (toggle (DescendantsOf family.id) family.children (namesOf family.partners))
    in
    List.concatMap (\family -> List.filterMap identity (belowPartners family :: List.map (aboveChild family) family.children)) whole.families


givenOrSurname : Person -> String
givenOrSurname p =
    Tree.firstKnown [ Tree.trimmedUnlessBlank p.given, Tree.trimmedUnlessBlank p.surname ]
        |> Maybe.withDefault "someone unnamed"


view : (Branch -> msg) -> Toggle -> Html msg
view onToggle toggle =
    let
        ( action, sign ) =
            if toggle.hidden then
                ( "Show", "M4 8h8M8 4v8" )

            else
                ( "Hide", "M4 8h8" )

        ( relatives, place ) =
            case toggle.branch of
                AncestorsOf _ ->
                    ( "ancestors", "branch-toggle--above" )

                DescendantsOf _ ->
                    ( "descendants", "branch-toggle--below" )

        label : String
        label =
            action ++ " " ++ relatives ++ " of " ++ toggle.name
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.classList [ ( "branch-toggle " ++ place, True ), ( "is-hiding", toggle.hidden ) ]
        , Attr.style "left" (px toggle.x)
        , Attr.style "top" (px toggle.y)
        , Attr.attribute "aria-label" label
        , Attr.title label
        , Events.onClick (onToggle toggle.branch)
        ]
        [ Svg.svg [ SvgAttr.viewBox "0 0 16 16", SvgAttr.width "16", SvgAttr.height "16", Attr.attribute "aria-hidden" "true" ]
            [ Svg.path [ SvgAttr.d sign, SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "2" ] [] ]
        ]
