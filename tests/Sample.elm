module Sample exposing (document, familyWithUnknownMarriage, featured, setFeatured, setPhoto, tree)

{-| A made-up family to test with: five generations and four
surnames, some people well documented and some barely known.
-}

import Date
import Dict
import Document exposing (Document)
import Tree exposing (Death(..), Family, FamilyId, Person, PersonId, Tree)


document : Document
document =
    Document.fromTree tree


setFeatured : Document.TieBreaker -> PersonId -> Bool -> Document -> Document
setFeatured tieBreaker id isFeatured =
    Document.updatePerson tieBreaker id (\p -> { p | featured = isFeatured })


setPhoto : PersonId -> String -> Document -> Document
setPhoto id photoUrl =
    Document.updatePerson 1 id (\p -> { p | photoUrl = Just photoUrl })


featured : Tree -> List PersonId
featured t =
    Dict.values t.people |> List.filter .featured |> List.map .id


tree : Tree
tree =
    { name = "The Hartley family"
    , about = Tree.unknownAbout
    , people = Dict.fromList (List.map (\p -> ( p.id, p )) people)
    , families =
        [ familyWithUnknownMarriage "thomas-ellen" [ "thomas", "ellen" ] [ "william", "albert", "rose" ] |> marriedIn 1889
        , familyWithUnknownMarriage "johan-maria" [ "johan", "maria" ] [ "ingrid" ]
        , familyWithUnknownMarriage "albert-ingrid" [ "albert", "ingrid" ] [ "margaret", "peter" ] |> marriedIn 1922
        , familyWithUnknownMarriage "margaret-raymond" [ "margaret", "raymond" ] [ "grace", "samuel" ] |> marriedIn 1950
        , familyWithUnknownMarriage "grace-david" [ "grace", "david" ] [ "lily" ] |> marriedIn 1981
        ]
    }


familyWithUnknownMarriage : FamilyId -> List PersonId -> List PersonId -> Family
familyWithUnknownMarriage id partners children =
    { id = id, partners = partners, marriage = Tree.unknownMarriage, children = children, unreadGedcom = Nothing }


marriedIn : Int -> Family -> Family
marriedIn year ({ marriage } as unmarried) =
    { unmarried | marriage = { marriage | date = Just (Date.fromYear year) } }


people : List Person
people =
    [ died "thomas" "Thomas" "Hartley" "Hartley" ( Just 1862, Just "Leeds" ) ( Just 1931, Just "Leeds" ) (Just "Wool comber") 4
    , died "ellen" "Ellen" "Hartley" "Byrne" ( Just 1866, Just "Cork" ) ( Just 1940, Just "Leeds" ) Nothing 3
    , died "johan" "Johan" "Lindqvist" "Lindqvist" ( Just 1870, Just "Gothenburg" ) ( Just 1944, Just "Hull" ) (Just "Ship’s carpenter") 5
        |> withPhoto
        |> withStory "Sailed from Gothenburg to Hull in 1896 as a ship’s carpenter and stayed."
    , died "maria" "Maria" "Lindqvist" "Svensson" ( Nothing, Nothing ) ( Just 1921, Just "Hull" ) Nothing 1
    , died "william" "William" "Hartley" "Hartley" ( Just 1891, Just "Leeds" ) ( Just 1917, Just "Passchendaele" ) (Just "Soldier") 6
        |> withPhoto
        |> withStory "Killed at Passchendaele, aged 26. His letters home survive."
        |> featuredOnChart
    , died "albert" "Albert" "Hartley" "Hartley" ( Just 1894, Just "Leeds" ) ( Just 1968, Just "Hull" ) (Just "Dock labourer") 3
    , died "rose" "Rose" "Hartley" "Hartley" ( Just 1897, Just "Leeds" ) ( Nothing, Nothing ) Nothing 1
    , withPhoto (died "ingrid" "Ingrid" "Hartley" "Lindqvist" ( Just 1899, Just "Hull" ) ( Just 1987, Just "Hull" ) (Just "Seamstress") 4)
    , died "margaret" "Margaret" "Okafor" "Hartley" ( Just 1925, Just "Hull" ) ( Just 2011, Just "London" ) (Just "Nurse") 5
        |> withPhoto
        |> withStory "Trained as a nurse in London, where she met Raymond."
    , died "peter" "Peter" "Hartley" "Hartley" ( Just 1928, Just "Hull" ) ( Just 1930, Nothing ) Nothing 1
    , withPhoto (died "raymond" "Raymond" "Okafor" "Okafor" ( Just 1922, Just "Lagos" ) ( Just 1999, Just "London" ) (Just "Engineer") 3)
    , withPhoto (living "grace" "Grace" "Chen" "Okafor" ( 1952, "London" ) (Just "Librarian") 2)
    , died "samuel" "Samuel" "Okafor" "Okafor" ( Just 1955, Just "London" ) ( Just 2019, Just "Leeds" ) Nothing 2
    , living "david" "David" "Chen" "Chen" ( 1950, "Hong Kong" ) Nothing 1
    , living "lily" "Lily" "Chen" "Chen" ( 1984, "London" ) (Just "Architect") 2
        |> withPhoto
        |> withStory "Started this tree in 2024 from her grandmother’s photo albums."
        |> featuredOnChart
    ]


died : PersonId -> String -> String -> String -> ( Maybe Int, Maybe String ) -> ( Maybe Int, Maybe String ) -> Maybe String -> Int -> Person
died id given surname birthSurname birth ( deathYear, deathPlace ) occupation sources =
    person id given surname birthSurname birth occupation sources (Died { death = { date = Maybe.map Date.fromYear deathYear, place = deathPlace }, burial = Tree.unknownEvent })


living : PersonId -> String -> String -> String -> ( Int, String ) -> Maybe String -> Int -> Person
living id given surname birthSurname ( born, birthPlace ) occupation sources =
    person id given surname birthSurname ( Just born, Just birthPlace ) occupation sources Living


person : PersonId -> String -> String -> String -> ( Maybe Int, Maybe String ) -> Maybe String -> Int -> Death -> Person
person id given surname birthSurname ( born, birthPlace ) occupation sources death =
    let
        unnamed : Person
        unnamed =
            Tree.unnamed id
    in
    { unnamed
        | given = given
        , surname = surname
        , birthSurname = birthSurname
        , born = Maybe.map Date.fromYear born
        , birthPlace = birthPlace
        , death = death
        , occupation = occupation
        , sources = sources
    }


withStory : String -> Person -> Person
withStory story p =
    { p | story = Just story }


featuredOnChart : Person -> Person
featuredOnChart p =
    { p | featured = True }


withPhoto : Person -> Person
withPhoto p =
    { p | photoUrl = Just silhouette }


{-| Nobody in the sample is real, so everyone with a photo shares this
outline of a head and shoulders.
-}
silhouette : String
silhouette =
    "photos/silhouette.svg"
