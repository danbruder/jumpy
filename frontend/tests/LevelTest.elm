module LevelTest exposing (suite)

import Expect
import Level
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Level codes"
        [ test "a code reads back to its world and rows" <|
            \_ ->
                let
                    rows =
                        String.toList "rrwwpl"
                in
                Level.parse (Level.code 9 rows) |> Expect.equal (Just ( 9, rows ))
        , test "every length round-trips" <|
            \_ ->
                List.range 1 40
                    |> List.map (\n -> List.repeat n 'g' ++ [ 'x' ])
                    |> List.all (\rows -> Level.parse (Level.code 5 rows) == Just ( 5, rows ))
                    |> Expect.equal True
        , test "codes are short" <|
            \_ -> String.length (Level.code 0 (String.toList "rgwwg")) |> Expect.equal 5
        , test "case and dashes don't matter" <|
            \_ ->
                let
                    c =
                        Level.code 10 (String.toList "lrfx")
                in
                Level.parse ("  " ++ String.toLower (String.left 2 c) ++ "-" ++ String.dropLeft 2 c) |> Expect.equal (Just ( 10, String.toList "lrfx" ))
        , test "junk isn't a level" <|
            \_ -> List.map Level.parse [ "", "Z", "0", "IOU", "0000000" ] |> Expect.equal [ Nothing, Nothing, Nothing, Nothing, Nothing ]
        ]
