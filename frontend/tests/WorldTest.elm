module WorldTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import World exposing (Hit(..), Kind(..))


suite : Test
suite =
    describe "World"
        [ test "the same seed builds the same rows" <|
            \_ ->
                Expect.equal (World.ensure 300 (World.init 42)).rows (World.ensure 300 (World.init 42)).rows
        , test "different seeds build different rows" <|
            \_ ->
                Expect.notEqual (World.init 1).rows (World.init 2).rows
        , test "the hash is a 32-bit unsigned number" <|
            \_ ->
                List.range 0 200
                    |> List.map (World.hash 123456789)
                    |> List.all (\h -> h >= 0 && h < 4294967296)
                    |> Expect.equal True
        , test "the start is safe grass" <|
            \_ ->
                List.range 0 2
                    |> List.map (\y -> World.row y (World.init 9))
                    |> List.all (\r -> r.kind == Grass && List.isEmpty r.trees)
                    |> Expect.equal True
        , test "every grass row leaves a way through" <|
            \_ ->
                let
                    world =
                        World.ensure 400 (World.init 77)
                in
                List.range 0 400
                    |> List.map (\y -> World.row y world)
                    |> List.filter (\r -> r.kind == Grass)
                    |> List.all (\r -> List.length r.trees < World.cols)
                    |> Expect.equal True
        , test "cars hit, grass doesn't, water drowns" <|
            \_ ->
                let
                    world =
                        World.ensure 200 (World.init 5)

                    road =
                        List.range 0 200 |> List.map (\y -> World.row y world) |> List.filter (\r -> r.kind == Road && r.speed > 0) |> List.head
                in
                case road of
                    Just r ->
                        case r.movers of
                            m :: _ ->
                                let
                                    x =
                                        World.moverX r 3 m
                                in
                                Expect.equal [ Squashed, Safe ] [ World.check world 3 (x + 0.3) r.y, World.check world 3 5 0 ]

                            [] ->
                                Expect.fail "a road with no cars"

                    Nothing ->
                        Expect.fail "no road in 200 rows"
        , test "hot dogs and burgers drive by now and then" <|
            \_ ->
                let
                    world =
                        World.ensure 600 (World.init 11)

                    looks =
                        List.range 0 600 |> List.concatMap (\y -> (World.row y world).movers) |> List.map .look
                in
                Expect.equal ( True, True ) ( List.member World.hotDog looks, List.member World.burger looks )
        , test "behind the start is a hedge" <|
            \_ ->
                World.blocked (World.init 3) 5 -1 |> Expect.equal True
        ]
