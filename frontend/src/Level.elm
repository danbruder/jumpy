module Level exposing
    ( Piece
    , Saved
    , code
    , maxRows
    , parse
    , pieces
    , seedOf
    , world
    )

{-| Levels people build. A level is one world and a stack of rows, and its
code packs both into a few characters (see `code`). The traffic is seeded
from the code itself, so a code always plays exactly the same, on every
page.
-}

import World exposing (World)


type alias Piece =
    { letter : Char, icon : String, name : String }


{-| A level saved to your list: its code, the name you gave it, when.
-}
type alias Saved =
    { code : String, name : String, at : Float }


maxRows : Int
maxRows =
    200


{-| Every kind of row you can stack, in the builder's order.
-}
pieces : List Piece
pieces =
    [ { letter = 'g', icon = "🌱", name = "Grass" }
    , { letter = 't', icon = "🌳", name = "Trees" }
    , { letter = 'r', icon = "🚗", name = "Road" }
    , { letter = 'f', icon = "🚚", name = "Busy road" }
    , { letter = 'x', icon = "🏎️", name = "Race lane" }
    , { letter = 'w', icon = "🪵", name = "River" }
    , { letter = 'p', icon = "🪷", name = "Lily pads" }
    , { letter = 'l', icon = "🚆", name = "Train tracks" }
    ]


{-| The worlds in code order: a code's first character is one of these.
-}
worldOrder : List Int
worldOrder =
    [ 0, 9, 10, 2, 4, 1, 3, 6, 11, 7, 12, 5 ]


{-| Crockford's base 32: no I, L, O or U, so codes read out loud cleanly.
-}
alphabet : List Char
alphabet =
    String.toList "0123456789ABCDEFGHJKMNPQRSTVWXYZ"


indexOf : a -> List a -> Maybe Int
indexOf x xs =
    List.indexedMap Tuple.pair xs |> List.filter (\( _, y ) -> y == x) |> List.head |> Maybe.map Tuple.first


charAt : Int -> Char
charAt i =
    List.drop i alphabet |> List.head |> Maybe.withDefault '0'


bits : Int -> Int -> List Int
bits width n =
    List.range 0 (width - 1) |> List.reverse |> List.map (\i -> modBy 2 (n // (2 ^ i)))


fromBits : List Int -> Int
fromBits =
    List.foldl (\b acc -> acc * 2 + b) 0


chunks : Int -> List a -> List (List a)
chunks k xs =
    if List.isEmpty xs then
        []

    else
        List.take k xs :: chunks k (List.drop k xs)


{-| A short code for a level: the world in one character, then the rows
packed three bits each (then a 1 bit to mark the end), five bits to a
character. Five rows make a five-character code.
-}
code : Int -> List Char -> String
code z rows =
    let
        w =
            indexOf z worldOrder |> Maybe.withDefault 0

        stream =
            List.concatMap (\c -> bits 3 (indexOf c (List.map .letter pieces) |> Maybe.withDefault 0)) rows ++ [ 1 ]

        padded =
            stream ++ List.repeat (modBy 5 (5 - modBy 5 (List.length stream))) 0
    in
    String.fromList (charAt w :: List.map (fromBits >> charAt) (chunks 5 padded))


{-| A code back into its world and rows (Nothing if it isn't one). Case,
spaces and dashes don't matter.
-}
parse : String -> Maybe ( Int, List Char )
parse raw =
    let
        clean =
            String.toUpper raw |> String.toList |> List.filter Char.isAlphaNum

        values =
            List.map (\c -> indexOf c alphabet) clean
    in
    case values of
        (Just w) :: rest ->
            if List.any ((==) Nothing) rest then
                Nothing

            else
                let
                    stream =
                        List.concatMap (Maybe.withDefault 0 >> bits 5) rest
                            |> List.reverse
                            |> dropZeros
                            |> List.drop 1
                            |> List.reverse

                    rows =
                        chunks 3 stream |> List.filterMap (\b -> List.drop (fromBits b) pieces |> List.head |> Maybe.map .letter)

                    z =
                        List.drop w worldOrder |> List.head
                in
                case z of
                    Just zz ->
                        -- Only the one true spelling of a level counts.
                        if not (List.isEmpty rows) && List.length rows <= maxRows && code zz rows == String.fromList clean then
                            Just ( zz, rows )

                        else
                            Nothing

                    Nothing ->
                        Nothing

        _ ->
            Nothing


dropZeros : List Int -> List Int
dropZeros xs =
    case xs of
        0 :: rest ->
            dropZeros rest

        _ ->
            xs


seedOf : String -> Int
seedOf c =
    String.foldl (\ch acc -> World.hash acc (Char.toCode ch)) 4242 c |> modBy 2147483647


world : Int -> List Char -> World
world z rows =
    World.initPlan z rows (seedOf (code z rows))
