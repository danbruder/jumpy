module WorldTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import World exposing (Hit(..), Kind(..))


suite : Test
suite =
    describe "World"
        [ test "level codes carry the seed and the worlds" <|
            \_ ->
                Expect.equal
                    (List.map (\( s, zs ) -> World.readLevelCode (World.levelCode s zs)) [ ( 0, [ 0 ] ), ( 2147483647, [ 0, 9, 10, 2, 4, 1, 3, 6, 11, 7, 12, 5 ] ), ( 12345, [ 4, 12 ] ) ])
                    [ Just ( 0, [ 0 ] ), Just ( 2147483647, [ 0, 9, 10, 2, 4, 1, 3, 6, 11, 7, 12, 5 ] ), Just ( 12345, [ 4, 12 ] ) ]
        , test "typed codes ignore case and dashes, and junk isn't a level" <|
            \_ ->
                Expect.equal
                    [ World.readLevelCode (String.toLower (World.levelCode 777 [ 0, 9 ])), World.readLevelCode "", World.readLevelCode "123", World.readLevelCode "ZZZZZZZZZZ" ]
                    [ Just ( 777, [ 0, 9 ] ), Nothing, Nothing, Nothing ]
        , test "the same seed builds the same rows" <|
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
                        World.ensure 3000 (World.init 12)

                    looks =
                        List.range 0 3000 |> List.concatMap (\y -> (World.row y world).movers) |> List.map .look
                in
                Expect.equal [ True, True, True ] [ List.member World.hotDog looks, List.member World.burger looks, List.member World.doubleDecker looks ]
        , test "wide roads come later: at most two lanes for the first 90 rows, three until 280" <|
            \_ ->
                let
                    widest seed upTo =
                        let
                            world =
                                World.ensure upTo (World.init seed)
                        in
                        List.range 0 upTo
                            |> List.map (\y -> (World.row y world).kind == Road)
                            |> List.foldl
                                (\isRoad ( run, best ) ->
                                    if isRoad then
                                        ( run + 1, max best (run + 1) )

                                    else
                                        ( 0, best )
                                )
                                ( 0, 0 )
                            |> Tuple.second
                in
                Expect.equal True
                    (List.all (\seed -> widest seed 90 <= 2 && widest seed 280 <= 3) (List.range 1 12))
        , test "ambulances are out about as often as fire trucks" <|
            \_ ->
                let
                    world =
                        World.ensure 3000 (World.initWith [ 10, 4 ] 7)

                    looks =
                        List.range 0 3000 |> List.concatMap (\y -> (World.row y world).movers) |> List.map .look

                    count l =
                        List.length (List.filter ((==) l) looks)

                    ( amb, fire ) =
                        ( count World.ambulance, count World.fireTruck )
                in
                Expect.equal True (amb > 0 && fire > 0 && toFloat amb > toFloat fire * 0.5 && toFloat amb < toFloat fire * 2)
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
                        List.all (\r -> not (has World.doubleDecker r) || r.zone == 10) rows

                    sushiInSakura =
                        List.all (\r -> not (has World.sushi r) || r.zone == 6 && not (r.zone == 10)) rows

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
                        List.range 1 20 |> List.concatMap (\k -> [ k * 30 - 1, k * 30, k * 30 + 1 ])
                in
                Expect.equal True (List.all (\y -> (World.row y world).kind == Grass) borders)
        , test "a world goes only through the zones it was given" <|
            \_ ->
                let
                    world =
                        World.ensure 400 (World.initWith [ 3, 0 ] 9)

                    seen =
                        List.range 0 400 |> List.map (\y -> (World.row y world).zone) |> List.foldl (\z acc -> if List.member z acc then acc else z :: acc) [] |> List.sort

                    entries =
                        List.range 0 400 |> List.filter (\y -> (World.row y world).entry)

                    alone =
                        World.ensure 200 (World.initWith [ 9 ] 9)
                in
                Expect.equal ( [ 0, 3 ], [ 30, 60, 90 ], [] )
                    ( seen
                    , List.take 3 entries
                    , List.range 0 200 |> List.filter (\y -> (World.row y alone).entry)
                    )
        , test "city and nature take turns in stretches" <|
            \_ ->
                Expect.equal [ False, False, False, True, True, False ] (List.map (\y -> World.zone World.allZones y == 10) [ -3, 10, 89, 90, 119, 120 ])
        , test "zones come in a fixed order and last 30 rows" <|
            \_ ->
                let
                    zones =
                        List.map (World.zone World.allZones) (List.range 0 800)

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
                        List.all (\( _, n ) -> n == 30) middle && List.length middle > 10
                in
                Expect.equal ( [ 0, 18, 9, 10, 2, 4, 1, 3, 16, 14, 6, 17, 19, 11, 7, 12, 15, 13, 5, 0 ], True, True )
                    ( List.map Tuple.first runs |> List.take 20
                    , lengthsOk
                    , World.zone World.allZones 29 == 0 && World.zone World.allZones 30 == 18
                    )
        , test "Candy World: desserts only on its roads, and it's on by default" <|
            \_ ->
                let
                    w =
                        World.ensure 1500 (World.initWith [ World.candy ] 5)

                    candyRows =
                        List.range 3 1500 |> List.map (\y -> World.row y w) |> List.filter (\r -> r.zone == World.candy)

                    looks =
                        candyRows |> List.filter (\r -> r.kind == World.Road) |> List.concatMap .movers |> List.map .look

                    desserts =
                        [ World.cupcakeCar, World.donutCar, World.macaronCar, World.cakeTruck, World.iceCream, World.cottonCandy ]
                in
                Expect.equal ( True, True, True )
                    ( not (List.isEmpty looks) && List.all (\l -> List.member l desserts) looks
                    , List.any (\r -> r.kind == World.Rail) candyRows && List.any (\r -> r.kind == World.River) candyRows
                    , List.member World.candy World.defaultZones
                    )
        , test "the Birthday world is a rare surprise: friendly roads and a party row" <|
            \_ ->
                let
                    zonesOf seed =
                        let
                            w =
                                World.ensure 1200 (World.init seed)
                        in
                        ( w, List.range 1 39 |> List.map (\k -> (World.row (k * 30 + 5) w).zone) )

                    all =
                        List.map zonesOf (List.range 1 60)

                    bdays =
                        all |> List.concatMap Tuple.second |> List.filter (\z -> z == World.birthday) |> List.length

                    friendly =
                        all
                            |> List.all
                                (\( w, _ ) ->
                                    List.range 0 1200
                                        |> List.map (\y -> World.row y w)
                                        |> List.filter (\r -> r.zone == World.birthday)
                                        |> List.all
                                            (\r ->
                                                (r.kind /= World.Road || List.all (\t -> World.check w (toFloat t * 0.37) 5 r.y == World.Safe) (List.range 0 40))
                                                    && (not (World.birthdaySign r) || (r.kind == World.Grass && List.isEmpty r.trees))
                                            )
                                )
                in
                Expect.equal ( True, True, True ) ( bdays > 10, bdays < 140, friendly )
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
