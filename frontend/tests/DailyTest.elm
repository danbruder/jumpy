module DailyTest exposing (suite)

import Daily
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Daily"
        [ test "a daily's seed leads back to its day" <|
            \_ ->
                [ "2026-12-16", "2027-01-02", "2028-02-29" ]
                    |> List.map (\d -> Daily.dayOf "2028-03-01" (Daily.seed d))
                    |> Expect.equal [ Just "2026-12-16", Just "2027-01-02", Just "2028-02-29" ]
        , test "today counts, tomorrow doesn't yet" <|
            \_ ->
                ( Daily.dayOf "2027-01-02" (Daily.seed "2027-01-02"), Daily.dayOf "2027-01-02" (Daily.seed "2027-01-03") )
                    |> Expect.equal ( Just "2027-01-02", Nothing )
        , test "any other level isn't a daily" <|
            \_ -> Daily.dayOf "2027-01-02" 42 |> Expect.equal Nothing
        , test "reads as a date" <|
            \_ -> Daily.label "2027-01-02" |> Expect.equal "Jan 2, 2027"
        ]
