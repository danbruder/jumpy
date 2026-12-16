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
Slot 12 is the repeat token and 15 the end, so they hold no world (-1);
the Birthday world (13) and the Fourth of July (14) came later.
-}
worldOrder : List Int
worldOrder =
    [ 0, 9, 10, 2, 4, 1, 3, 6, 11, 7, 12, 5, -1, 13, 14 ]


{-| Worlds that came after every slot was taken. They're written as a
repeat token with a count of zero (which a real repeat never uses) and
then 4 bits: the world's place in this list. Candy World (15) is first,
then the Ancient Graveyard (16), the Campground (17) Pirate Cove (19) and
the Farm (18).
-}
moreWorlds : List Int
moreWorlds =
    [ 15, 16, 17, 19, 18 ]


{-| The bits that switch to world z.
-}
worldBits : Int -> List Int
worldBits z =
    case indexOf z worldOrder of
        Just i ->
            1 :: bits 4 i

        Nothing ->
            1 :: bits 4 12 ++ bits 6 0 ++ bits 4 (indexOf z moreWorlds |> Maybe.withDefault 0)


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


{-| A short code for a level. Rows are packed into bits: a world change is
`1` and the world (4 bits), a row is `0` and its kind (3 bits), `11100` and
6 bits repeats the row before 3 to 65 more times, and `11111` ends it; then five bits to a character. Five meadow rows make a six-character
code. A code always starts with a world, so its first character is G or later.
-}
code : List ( Char, Int ) -> String
code rows =
    let
        pieceBits c =
            0 :: bits 3 (indexOf c (List.map .letter pieces) |> Maybe.withDefault 0)

        step ( ( c, z ), n ) ( prev, acc ) =
            let
                switch =
                    if Just z /= prev then
                        worldBits z

                    else
                        []
            in
            ( Just z, acc ++ switch ++ pieceBits c ++ repeatBits (n - 1) (pieceBits c) )

        stream =
            Tuple.second (List.foldl step ( Nothing, [] ) (runs rows)) ++ [ 1, 1, 1, 1, 1 ]
    in
    pack stream


{-| How codes were spelled before repeats: every row written out. They
still read.
-}
plainCode : List ( Char, Int ) -> String
plainCode rows =
    let
        step ( c, z ) ( prev, acc ) =
            let
                switch =
                    if Just z /= prev then
                        worldBits z

                    else
                        []
            in
            ( Just z, acc ++ switch ++ (0 :: bits 3 (indexOf c (List.map .letter pieces) |> Maybe.withDefault 0)) )
    in
    pack (Tuple.second (List.foldl step ( Nothing, [] ) rows) ++ [ 1, 1, 1, 1, 1 ])


{-| The bits for `r` more of the row just written (`one` is a single row):
runs of 3 to 65 as a repeat token, anything left over row by row.
-}
repeatBits : Int -> List Int -> List Int
repeatBits r one =
    if r >= 3 then
        let
            k =
                min r 65
        in
        1 :: bits 4 12 ++ bits 6 (k - 2) ++ repeatBits (r - k) one

    else
        List.concat (List.repeat r one)


{-| Rows grouped into runs of the same row: (row, how many).
-}
runs : List ( Char, Int ) -> List ( ( Char, Int ), Int )
runs rows =
    List.foldr
        (\row acc ->
            case acc of
                ( r, n ) :: more ->
                    if r == row then
                        ( r, n + 1 ) :: more

                    else
                        ( row, 1 ) :: acc

                [] ->
                    [ ( row, 1 ) ]
        )
        []
        rows


pack : List Int -> String
pack stream =
    let
        padded =
            stream ++ List.repeat (modBy 5 (5 - modBy 5 (List.length stream))) 0
    in
    String.fromList (List.map (fromBits >> charAt) (chunks 5 padded))


{-| A code back into its rows (Nothing if it isn't one). Case, spaces and
dashes don't matter. Codes from the first builder (one world for the whole
level, first character 0 to B) still read.
-}
parse : String -> Maybe (List ( Char, Int ))
parse raw =
    let
        clean =
            String.toUpper raw |> String.toList |> List.filter Char.isAlphaNum

        values =
            List.filterMap (\c -> indexOf c alphabet) clean

        stream =
            List.concatMap (bits 5) values

        rows =
            case values of
                first :: rest ->
                    if first < 12 then
                        legacy first rest

                    else
                        read Nothing stream []

                [] ->
                    Nothing

        ok r =
            not (List.isEmpty r)
                && List.length r <= maxRows
                && List.length values == List.length clean
                && List.member (String.fromList clean) [ code r, plainCode r, legacyCode r ]
    in
    rows |> Maybe.andThen (\r -> if ok r then Just r else Nothing)


read : Maybe Int -> List Int -> List ( Char, Int ) -> Maybe (List ( Char, Int ))
read z stream acc =
    case stream of
        1 :: rest ->
            let
                w =
                    fromBits (List.take 4 rest)
            in
            if List.length rest < 4 then
                Nothing

            else if w == 15 then
                Just (List.reverse acc)

            else if w == 12 && List.take 6 (List.drop 4 rest) == [ 0, 0, 0, 0, 0, 0 ] then
                -- A later world (see `moreWorlds`).
                if List.length rest < 14 then
                    Nothing

                else
                    List.drop (fromBits (List.take 4 (List.drop 10 rest))) moreWorlds |> List.head |> Maybe.andThen (\zz -> read (Just zz) (List.drop 14 rest) acc)

            else if w == 12 then
                -- The row before, 3 to 65 more times.
                case acc of
                    last :: _ ->
                        if List.length rest < 10 then
                            Nothing

                        else
                            read z (List.drop 10 rest) (List.repeat (fromBits (List.take 6 (List.drop 4 rest)) + 2) last ++ acc)

                    [] ->
                        Nothing

            else
                List.drop w worldOrder |> List.head |> Maybe.andThen (\zz -> read (Just zz) (List.drop 4 rest) acc)

        0 :: rest ->
            case ( z, List.drop (fromBits (List.take 3 rest)) pieces |> List.head ) of
                ( Just zz, Just p ) ->
                    if List.length rest < 3 then
                        Nothing

                    else
                        read z (List.drop 3 rest) (( p.letter, zz ) :: acc)

                _ ->
                    Nothing

        _ ->
            Nothing


{-| The first builder's codes: a world, then rows three bits each and a 1.
-}
legacy : Int -> List Int -> Maybe (List ( Char, Int ))
legacy w rest =
    let
        stream =
            List.concatMap (bits 5) rest |> List.reverse |> dropZeros |> List.drop 1 |> List.reverse

        letters =
            chunks 3 stream |> List.filterMap (\b -> List.drop (fromBits b) pieces |> List.head |> Maybe.map .letter)
    in
    List.drop w worldOrder |> List.head |> Maybe.map (\z -> List.map (\c -> ( c, z )) letters)


legacyCode : List ( Char, Int ) -> String
legacyCode rows =
    case rows of
        ( _, z ) :: _ ->
            if List.all (\( _, zz ) -> zz == z) rows && List.member z worldOrder then
                String.fromChar (charAt (indexOf z worldOrder |> Maybe.withDefault 0))
                    ++ pack (List.concatMap (\( c, _ ) -> bits 3 (indexOf c (List.map .letter pieces) |> Maybe.withDefault 0)) rows ++ [ 1 ])

            else
                ""

        [] ->
            ""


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


world : List ( Char, Int ) -> World
world rows =
    World.initPlan rows (seedOf (code rows))
