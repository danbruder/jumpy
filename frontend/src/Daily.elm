module Daily exposing (dayOf, label, seed)

{-| The daily challenge's road for each day, and which day a road was for.
-}

import World


{-| Everyone gets the same world on the same day ("2027-01-02").
-}
seed : String -> Int
seed day =
    String.foldl (\c acc -> World.hash acc (Char.toCode c)) 2026 day


{-| The day whose daily had this seed, if any did, up to `today`. Nothing
extra is stored with a favorite, so dailies starred long ago have their day
too. (Days like "2027-02-31" are tried as well; they're never anyone's.)
-}
dayOf : String -> Int -> Maybe String
dayOf today s =
    let
        year =
            String.left 4 today |> String.toInt |> Maybe.withDefault firstYear

        two n =
            String.padLeft 2 '0' (String.fromInt n)

        months =
            List.range firstYear year
                |> List.concatMap (\y -> List.map (\m -> String.fromInt y ++ "-" ++ two m) (List.range 1 12))
                |> List.filter (\m -> m >= firstMonth && m <= String.left 7 today)
    in
    months
        |> List.concatMap (\m -> List.map (\d -> m ++ "-" ++ two d) (List.range 1 31))
        |> List.filter (\day -> day <= today && seed day == s)
        |> List.head


{-| The month of the first daily. -}
firstMonth : String
firstMonth =
    "2026-12"


firstYear : Int
firstYear =
    2026


{-| "2027-01-02" as "Jan 2, 2027".
-}
label : String -> String
label day =
    case List.map String.toInt (String.split "-" day) of
        [ Just y, Just m, Just d ] ->
            (List.drop (m - 1) [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ] |> List.head |> Maybe.withDefault "")
                ++ " "
                ++ String.fromInt d
                ++ ", "
                ++ String.fromInt y

        _ ->
            day
