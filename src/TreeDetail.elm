module TreeDetail exposing (Detail(..), field)

{-| A tree's name is edited apart from these, since it always has one.
-}

import Field exposing (Field)
import Tree exposing (About)


type Detail
    = Description
    | Author
    | Address
    | Phone
    | Email


field : Detail -> Field About
field detail =
    case detail of
        Description ->
            Field.optional "Description" .description (\known about -> { about | description = known })

        Author ->
            Field.optional "Author" .author (\known about -> { about | author = known })

        Address ->
            Field.optional "Address" .address (\known about -> { about | address = known })

        Phone ->
            Field.optional "Phone" .phone (\known about -> { about | phone = known })

        Email ->
            Field.optional "Email" .email (\known about -> { about | email = known })
