module Sample exposing (document, featured, setFeatured, setPhoto, tree)

{-| A made-up family to test with: five generations and four
surnames, some people well documented and some barely known.
-}

import Dict
import Document exposing (Document)
import Tree exposing (Death(..), Person, PersonId, Tree)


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
    , people = Dict.fromList (List.map (\p -> ( p.id, p )) people)
    , families =
        [ { id = "thomas-ellen", partners = [ "thomas", "ellen" ], married = Just 1889, children = [ "william", "albert", "rose" ] }
        , { id = "johan-maria", partners = [ "johan", "maria" ], married = Nothing, children = [ "ingrid" ] }
        , { id = "albert-ingrid", partners = [ "albert", "ingrid" ], married = Just 1922, children = [ "margaret", "peter" ] }
        , { id = "margaret-raymond", partners = [ "margaret", "raymond" ], married = Just 1950, children = [ "grace", "samuel" ] }
        , { id = "grace-david", partners = [ "grace", "david" ], married = Just 1981, children = [ "lily" ] }
        ]
    }


people : List Person
people =
    [ died "thomas" "Thomas" "Hartley" "Hartley" ( Just 1862, Just "Leeds" ) ( Just 1931, Just "Leeds" ) (Just "Wool comber") 4
    , died "ellen" "Ellen" "Hartley" "Byrne" ( Just 1866, Just "Cork" ) ( Just 1940, Just "Leeds" ) Nothing 3
    , { id = "johan"
      , given = "Johan"
      , surname = "Lindqvist"
      , birthSurname = "Lindqvist"
      , born = Just 1870
      , birthPlace = Just "Gothenburg"
      , death = Died { year = Just 1944, place = Just "Hull" }
      , occupation = Just "Ship’s carpenter"
      , photoUrl = Just silhouette
      , story = Just "Sailed from Gothenburg to Hull in 1896 as a ship’s carpenter and stayed."
      , sources = 5
      , featured = False
      }
    , died "maria" "Maria" "Lindqvist" "Svensson" ( Nothing, Nothing ) ( Just 1921, Just "Hull" ) Nothing 1
    , { id = "william"
      , given = "William"
      , surname = "Hartley"
      , birthSurname = "Hartley"
      , born = Just 1891
      , birthPlace = Just "Leeds"
      , death = Died { year = Just 1917, place = Just "Passchendaele" }
      , occupation = Just "Soldier"
      , photoUrl = Just silhouette
      , story = Just "Killed at Passchendaele, aged 26. His letters home survive."
      , sources = 6
      , featured = True
      }
    , died "albert" "Albert" "Hartley" "Hartley" ( Just 1894, Just "Leeds" ) ( Just 1968, Just "Hull" ) (Just "Dock labourer") 3
    , died "rose" "Rose" "Hartley" "Hartley" ( Just 1897, Just "Leeds" ) ( Nothing, Nothing ) Nothing 1
    , withPhoto (died "ingrid" "Ingrid" "Hartley" "Lindqvist" ( Just 1899, Just "Hull" ) ( Just 1987, Just "Hull" ) (Just "Seamstress") 4)
    , { id = "margaret"
      , given = "Margaret"
      , surname = "Okafor"
      , birthSurname = "Hartley"
      , born = Just 1925
      , birthPlace = Just "Hull"
      , death = Died { year = Just 2011, place = Just "London" }
      , occupation = Just "Nurse"
      , photoUrl = Just silhouette
      , story = Just "Trained as a nurse in London, where she met Raymond."
      , sources = 5
      , featured = False
      }
    , died "peter" "Peter" "Hartley" "Hartley" ( Just 1928, Just "Hull" ) ( Just 1930, Nothing ) Nothing 1
    , withPhoto (died "raymond" "Raymond" "Okafor" "Okafor" ( Just 1922, Just "Lagos" ) ( Just 1999, Just "London" ) (Just "Engineer") 3)
    , withPhoto (living "grace" "Grace" "Chen" "Okafor" ( 1952, "London" ) (Just "Librarian") 2)
    , died "samuel" "Samuel" "Okafor" "Okafor" ( Just 1955, Just "London" ) ( Just 2019, Just "Leeds" ) Nothing 2
    , living "david" "David" "Chen" "Chen" ( 1950, "Hong Kong" ) Nothing 1
    , { id = "lily"
      , given = "Lily"
      , surname = "Chen"
      , birthSurname = "Chen"
      , born = Just 1984
      , birthPlace = Just "London"
      , death = Living
      , occupation = Just "Architect"
      , photoUrl = Just silhouette
      , story = Just "Started this tree in 2024 from her grandmother’s photo albums."
      , sources = 2
      , featured = True
      }
    ]


died : PersonId -> String -> String -> String -> ( Maybe Int, Maybe String ) -> ( Maybe Int, Maybe String ) -> Maybe String -> Int -> Person
died id given surname birthSurname ( born, birthPlace ) ( deathYear, deathPlace ) occupation sources =
    { id = id
    , given = given
    , surname = surname
    , birthSurname = birthSurname
    , born = born
    , birthPlace = birthPlace
    , death = Died { year = deathYear, place = deathPlace }
    , occupation = occupation
    , photoUrl = Nothing
    , story = Nothing
    , sources = sources
    , featured = False
    }


living : PersonId -> String -> String -> String -> ( Int, String ) -> Maybe String -> Int -> Person
living id given surname birthSurname ( born, birthPlace ) occupation sources =
    { id = id
    , given = given
    , surname = surname
    , birthSurname = birthSurname
    , born = Just born
    , birthPlace = Just birthPlace
    , death = Living
    , occupation = occupation
    , photoUrl = Nothing
    , story = Nothing
    , sources = sources
    , featured = False
    }


withPhoto : Person -> Person
withPhoto p =
    { p | photoUrl = Just silhouette }


{-| Nobody in the sample is real, so everyone with a photo shares this
outline of a head and shoulders.
-}
silhouette : String
silhouette =
    "photos/silhouette.svg"
