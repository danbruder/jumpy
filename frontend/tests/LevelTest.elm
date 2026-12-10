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
        , test "every length round-trips" <|
            \_ ->
                List.range 1 40
                    |> List.map (\n -> rowsOf 5 (String.repeat n "g") ++ rowsOf 12 "x")
                    |> List.all (\rows -> Level.parse (Level.code rows) == Just rows)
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
        , test "junk isn't a level" <|
            \_ -> List.map Level.parse [ "", "Z", "0", "IOU", "0000000", "ZZZZ" ] |> Expect.equal [ Nothing, Nothing, Nothing, Nothing, Nothing, Nothing ]
        ]
