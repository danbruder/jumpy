module LevelTest exposing (suite)

import Expect
import Level
import Test exposing (Test, describe, test)


rowsOf : Int -> String -> List ( Char, Int )
rowsOf z s =
    List.map (\c -> ( c, z )) (String.toList s)


suite : Test
suite =
    describe "Level codes"
        [ test "a code reads back to its rows and worlds" <|
            \_ ->
                let
                    rows =
                        rowsOf 0 "rg" ++ rowsOf 4 "wwp" ++ rowsOf 10 "lrfx"
                in
                Level.parse (Level.code rows) |> Expect.equal (Just rows)
        , test "Candy World rows round-trip, alone and mixed with other worlds" <|
            \_ ->
                let
                    alone =
                        rowsOf 15 "rgwwpl"

                    mixed =
                        rowsOf 0 "rg" ++ rowsOf 15 (String.repeat 7 "w" ++ "lt") ++ rowsOf 14 "f" ++ rowsOf 16 "wwlt" ++ rowsOf 17 "rpw" ++ rowsOf 19 "gwptr" ++ rowsOf 18 "rwlg" ++ rowsOf 15 "x"
                in
                ( Level.parse (Level.code alone), Level.parse (Level.code mixed) ) |> Expect.equal ( Just alone, Just mixed )
        , test "every length round-trips" <|
            \_ ->
                List.range 1 40
                    |> List.map (\n -> rowsOf 5 (String.repeat n "g") ++ rowsOf 12 "x")
                    |> List.all (\rows -> Level.parse (Level.code rows) == Just rows)
                    |> Expect.equal True
        , test "long runs of the same row pack small" <|
            \_ ->
                let
                    rows =
                        rowsOf 12 (String.repeat 84 "g") ++ rowsOf 12 "rrrr" ++ rowsOf 0 (String.repeat 20 "w" ++ "gg")
                in
                ( Level.parse (Level.code rows) == Just rows, String.length (Level.code rows) < 20 )
                    |> Expect.equal ( True, True )
        , test "runs of every length round-trip" <|
            \_ ->
                List.range 1 60
                    |> List.all (\n -> Level.parse (Level.code (rowsOf 3 (String.repeat n "l"))) == Just (rowsOf 3 (String.repeat n "l")))
                    |> Expect.equal True
        , test "codes are short" <|
            \_ -> String.length (Level.code (rowsOf 0 "rgwwg")) |> Expect.equal 6
        , test "case and dashes don't matter" <|
            \_ ->
                let
                    c =
                        Level.code (rowsOf 10 "lrfx")
                in
                Level.parse ("  " ++ String.toLower (String.left 2 c) ++ "-" ++ String.dropLeft 2 c) |> Expect.equal (Just (rowsOf 10 "lrfx"))
        , test "codes from the first builder still read" <|
            \_ -> Level.parse "19BEY" |> Expect.equal (Just (rowsOf 9 "rrwwpl"))
        , test "codes spelled before repeats still read" <|
            \_ -> Level.parse "G00000000000000000000000003W" |> Maybe.map List.length |> Expect.equal (Just 32)
        , test "junk isn't a level" <|
            \_ -> List.map Level.parse [ "", "Z", "0", "IOU", "0000000", "ZZZZ" ] |> Expect.equal [ Nothing, Nothing, Nothing, Nothing, Nothing, Nothing ]
        ]
