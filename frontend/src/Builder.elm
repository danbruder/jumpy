module Builder exposing (Model, Msg, Out(..), fromCode, init, update, view)

{-| The level builder (`/build`): pick a world, pick the kind of the next
row and stack it on top, take rows out, then play it, save it or share its
code. Its own model/update/view, like the admin page.
-}

import Draw
import Html exposing (..)
import Html.Attributes as A exposing (class, classList)
import Html.Events as E
import Level
import Set
import World


type alias Model =
    { zone : Int
    , rows : List Char
    , pick : Char
    , name : String
    , editing : Maybe String
    , copied : Bool
    , saved : Bool
    , world : World.World
    }


init : Model
init =
    rebuild { zone = 0, rows = [ 'r', 'g', 'w', 'w', 'g' ], pick = 'r', name = "", editing = Nothing, copied = False, saved = False, world = World.init 1 }


{-| The preview's world, built once per change (not every frame).
-}
rebuild : Model -> Model
rebuild model =
    { model | world = Level.world model.zone model.rows }


{-| Open a level to change it (`editing` is its code in your list).
-}
fromCode : String -> Maybe Level.Saved -> Maybe Model
fromCode c saved =
    Level.parse c
        |> Maybe.map
            (\( z, rows ) ->
                rebuild
                { init
                    | zone = z
                    , rows = rows
                    , name = saved |> Maybe.map .name |> Maybe.withDefault ""
                    , editing = Maybe.map .code saved
                    , saved = saved /= Nothing
                }
            )


type Msg
    = PickWorld Int
    | PickPiece Char
    | Add
    | Remove Int
    | Clear
    | Name String
    | Play
    | Save
    | Copy


{-| What the page around the builder has to do.
-}
type Out
    = PlayIt String
    | SaveIt { code : String, name : String, replaces : Maybe String }
    | CopyIt String


update : Msg -> Model -> ( Model, Maybe Out )
update msg model =
    let
        changed m =
            ( rebuild { m | copied = False, saved = False }, Nothing )
    in
    case msg of
        PickWorld z ->
            changed { model | zone = z }

        PickPiece c ->
            ( { model | pick = c }, Nothing )

        Add ->
            if List.length model.rows >= Level.maxRows then
                ( model, Nothing )

            else
                changed { model | rows = model.rows ++ [ model.pick ] }

        Remove i ->
            changed { model | rows = List.take i model.rows ++ List.drop (i + 1) model.rows }

        Clear ->
            changed { model | rows = [], editing = Nothing, name = "" }

        Name s ->
            ( { model | name = String.left 30 s, saved = False }, Nothing )

        Play ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( model, Just (PlayIt (Level.code model.zone model.rows)) )

        Save ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                let
                    c =
                        Level.code model.zone model.rows
                in
                ( { model | editing = Just c, saved = True }
                , Just (SaveIt { code = c, name = nameOr model, replaces = model.editing })
                )

        Copy ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( { model | copied = True }, Just (CopyIt (Level.code model.zone model.rows)) )


nameOr : Model -> String
nameOr model =
    if String.trim model.name == "" then
        "My level"

    else
        String.trim model.name



-- VIEW


{-| Pixels per tile in the preview.
-}
tile : Float
tile =
    26


worlds : List ( Int, String, String )
worlds =
    [ ( 0, "🌼", "Meadow" )
    , ( 9, "🏖️", "Beach" )
    , ( 10, "🏙️", "City" )
    , ( 2, "🌵", "Desert" )
    , ( 4, "🌋", "Volcano" )
    , ( 1, "❄️", "Winter" )
    , ( 3, "🌙", "Night" )
    , ( 6, "🌸", "Sakura" )
    , ( 11, "🍁", "Crimson" )
    , ( 7, "🎅", "North Pole" )
    , ( 12, "🚀", "Moon" )
    , ( 5, "🌈", "Rainbow" )
    ]


pieceOf : Char -> Level.Piece
pieceOf c =
    Level.pieces |> List.filter (\p -> p.letter == c) |> List.head |> Maybe.withDefault { letter = c, icon = "?", name = "?" }


view : Float -> (Msg -> msg) -> Html msg -> Model -> Html msg
view now wrap topBar model =
    let
        n =
            List.length model.rows

        full =
            n >= Level.maxRows
    in
    div [ class "overlay home builder-page" ]
        [ topBar
        , div [ class "card builder" ]
            [ h2 [] [ text "🛠️ Level builder" ]
            , p [ class "muted small-note" ] [ text "Pick the next row, add it on top, and play your level. Reach the flag to win." ]
            , input
                [ class "builder-name"
                , A.value model.name
                , A.placeholder "Name your level"
                , A.maxlength 30
                , A.attribute "aria-label" "Level name"
                , E.onInput (wrap << Name)
                ]
                []
            , h3 [ class "builder-label" ] [ text "World" ]
            , div [ class "builder-worlds" ]
                (List.map
                    (\( z, icon, name ) ->
                        button
                            [ classList [ ( "builder-world", True ), ( "on", z == model.zone ) ]
                            , E.onClick (wrap (PickWorld z))
                            , A.attribute "aria-pressed" (boolAttr (z == model.zone))
                            ]
                            [ span [ class "bw-icon" ] [ text icon ], text name ]
                    )
                    worlds
                )
            , h3 [ class "builder-label" ] [ text "Next row" ]
            , div [ class "builder-pieces" ]
                (List.map
                    (\p ->
                        button
                            [ classList [ ( "builder-piece", True ), ( "on", p.letter == model.pick ) ]
                            , E.onClick (wrap (PickPiece p.letter))
                            , A.attribute "aria-pressed" (boolAttr (p.letter == model.pick))
                            ]
                            [ span [ class "bp-icon" ] [ text p.icon ], span [] [ text p.name ] ]
                    )
                    Level.pieces
                )
            , button [ class "btn primary builder-add", E.onClick (wrap Add), A.disabled full ]
                [ text
                    (if full then
                        "That's the most rows a level can have"

                     else
                        "+ Add " ++ (pieceOf model.pick).icon ++ " " ++ String.toLower (pieceOf model.pick).name ++ " on top"
                    )
                ]
            , preview now wrap model
            , p [ class "muted small-note" ]
                [ text (String.fromInt n ++ (if n == 1 then " row" else " rows"))
                , if n > 0 then
                    span [ class "builder-code" ] [ text (" · " ++ Level.code model.zone model.rows) ]

                  else
                    text ""
                ]
            , div [ class "actions builder-actions" ]
                [ button [ class "btn primary big", E.onClick (wrap Play), A.disabled (n == 0) ] [ text "▶ Play" ]
                , button [ class "btn", E.onClick (wrap Save), A.disabled (n == 0) ]
                    [ text
                        (if model.saved then
                            "Saved ✓"

                         else
                            "Save"
                        )
                    ]
                , button [ class "btn", E.onClick (wrap Copy), A.disabled (n == 0) ]
                    [ text
                        (if model.copied then
                            "Copied!"

                         else
                            "Copy code"
                        )
                    ]
                , button [ class "btn danger", E.onClick (wrap Clear), A.disabled (n == 0) ] [ text "Clear" ]
                ]
            ]
        ]


boolAttr : Bool -> String
boolAttr b =
    if b then
        "true"

    else
        "false"


{-| The level as it'll look, top row first, with a ✕ beside each of your
rows. The start row is at the bottom and the flag at the top.
-}
preview : Float -> (Msg -> msg) -> Model -> Html msg
preview now wrap model =
    let
        n =
            List.length model.rows

        world =
            model.world

        -- Rows 0 (start) to n + 1 (the flag), and a row of hedge above.
        h =
            toFloat (n + 3)

        label y =
            if y == n + 2 then
                li [ class "bl-row bl-edge" ] []

            else if y == n + 1 then
                li [ class "bl-row bl-edge" ] [ span [ class "bl-name" ] [ text "🏁 Finish" ] ]

            else if y == 0 then
                li [ class "bl-row bl-edge" ] [ span [ class "bl-name" ] [ text "🐣 Start" ] ]

            else
                let
                    p =
                        List.drop (y - 1) model.rows |> List.head |> Maybe.withDefault 'g' |> pieceOf
                in
                li [ class "bl-row" ]
                    [ span [ class "bl-name" ] [ text (p.icon ++ " " ++ p.name) ]
                    , button
                        [ class "bl-remove"
                        , E.onClick (wrap (Remove (y - 1)))
                        , A.attribute "aria-label" ("Remove row " ++ String.fromInt y ++ ", " ++ p.name)
                        , A.title "Remove this row"
                        ]
                        [ text "✕" ]
                    ]
    in
    div [ class "builder-preview" ]
        [ div [ class "bl-strip", A.style "height" (px (h * tile)) ]
            [ div [ class "bl-scene", A.style "width" (px (toFloat World.cols * tile)), A.style "height" (px (h * tile)) ]
                [ Draw.scene
                    { world = world
                    , t = now / 1000
                    , cam = toFloat (n + 2) - h * 0.62
                    , left = 0
                    , width = toFloat World.cols
                    , height = h
                    , pips = []
                    , fog = Nothing
                    , fx = []
                    , taken = Set.empty
                    , goal = World.planGoal world
                    }
                ]
            , ul [ class "bl-rows", A.style "--tile" (px tile) ] (List.map label (List.range 0 (n + 2) |> List.reverse))
            ]
        ]


px : Float -> String
px v =
    String.fromFloat v ++ "px"
