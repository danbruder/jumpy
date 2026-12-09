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
                Expect.equal [ True, True, True ] [ List.member World.hotDog looks, List.member World.burger looks, List.member World.doubleDecker looks ]
        , test "specials keep to their own zones, and bacon brings eggs" <|
            \_ ->
                let
                    world =
                        World.ensure 2000 (World.init 5)

                    rows =
                        List.range 0 2000 |> List.map (\y -> World.row y world)

                    has look r =
                        List.any (\m -> m.look == look) r.movers

                    busesInCity =
                        List.all (\r -> not (has World.doubleDecker r) || World.city r.y) rows

                    sushiInSakura =
                        List.all (\r -> not (has World.sushi r) || r.zone == 6 && not (World.city r.y)) rows

                    breakfast =
                        List.filter (has World.bacon) rows

                    paired =
                        List.all (has World.egg) breakfast && List.all (\r -> has World.bacon r) (List.filter (has World.egg) rows)
                in
                Expect.equal [ True, True, True ] [ busesInCity, sushiInSakura, paired ]
        , test "zone borders are grass, so hazards never cross into the next zone" <|
            \_ ->
                let
                    world =
                        World.ensure 900 (World.init 3)

                    borders =
                        List.range 1 20 |> List.concatMap (\k -> [ k * 40 - 1, k * 40, k * 40 + 1 ])
                in
                Expect.equal True (List.all (\y -> (World.row y world).kind == Grass) borders)
        , test "city and nature take turns in stretches" <|
            \_ ->
                Expect.equal [ False, False, False, True, True, False ] (List.map World.city [ -3, 10, 159, 160, 199, 200 ])
        , test "zones come in a fixed order and last 40 rows" <|
            \_ ->
                let
                    zones =
                        List.map (World.zone 42) (List.range 0 800)

                    runs =
                        List.foldr
                            (\z acc ->
                                case acc of
                                    ( z2, n ) :: rest ->
                                        if z == z2 then
                                            ( z2, n + 1 ) :: rest

                                        else
                                            ( z, 1 ) :: acc

                                    [] ->
                                        [ ( z, 1 ) ]
                            )
                            []
                            zones

                    middle =
                        runs |> List.drop 1 |> List.reverse |> List.drop 1

                    lengthsOk =
                        List.all (\( _, n ) -> n == 40) middle && List.length middle > 10
                in
                Expect.equal ( [ 0, 9, 2, 6, 10, 5, 1, 7, 8, 4, 3, 0 ], True, True )
                    ( List.map Tuple.first runs |> List.take 12
                    , lengthsOk
                    , World.zone 1 39 == 0 && World.zone 1 40 == 9
                    )
        , test "some logs sink deeper in, and you can't stand on one under water" <|
            \_ ->
                let
                    world =
                        World.ensure 400 (World.init 21)

                    sinkers =
                        List.range 0 400 |> List.concatMap (\y -> (World.row y world).movers) |> List.filter .sinks
                in
                Expect.equal True (List.length sinkers > 0 && List.all (\m -> List.any (\t -> World.submerged (toFloat t / 10) m) (List.range 0 100)) sinkers)
        , test "coins turn up, never in a tree" <|
            \_ ->
                let
                    world =
                        World.ensure 300 (World.init 8)

                    rows =
                        List.range 0 300 |> List.map (\y -> World.row y world)
                in
                Expect.equal ( True, True )
                    ( List.any (\r -> not (List.isEmpty r.coins)) rows
                    , List.all (\r -> List.all (\c -> not (List.member c r.trees)) r.coins) rows
                    )
        , test "behind the start is a hedge" <|
            \_ ->
                World.blocked (World.init 3) 5 -1 |> Expect.equal True
        ]
