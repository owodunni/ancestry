module TreeDetail exposing (Detail(..), label, set, shown)

{-| The details about a tree as a whole that can be edited one at a time, as
text. Its name is edited apart from these, since a tree always has one.
-}

import Tree exposing (About)


type Detail
    = Description
    | Author
    | Address
    | Phone
    | Email


label : Detail -> String
label detail =
    case detail of
        Description ->
            "Description"

        Author ->
            "Author"

        Address ->
            "Address"

        Phone ->
            "Phone"

        Email ->
            "Email"


shown : Detail -> About -> String
shown detail about =
    Maybe.withDefault ""
        (case detail of
            Description ->
                about.description

            Author ->
                about.author

            Address ->
                about.address

            Phone ->
                about.phone

            Email ->
                about.email
        )


set : Detail -> String -> About -> About
set detail typed about =
    let
        known : Maybe String
        known =
            Tree.trimmedUnlessBlank typed
    in
    case detail of
        Description ->
            { about | description = known }

        Author ->
            { about | author = known }

        Address ->
            { about | address = known }

        Phone ->
            { about | phone = known }

        Email ->
            { about | email = known }
