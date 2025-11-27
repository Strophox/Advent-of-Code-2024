import List exposing (..)
import Html exposing (div, text, pre)
import Html.Attributes exposing (style)
import Parser exposing ((|.), (|=), succeed, int, symbol, chompWhile, oneOf, Step(..))

main =
  div
    [ style "background-color" "#0F0F23"
    , style "color" "#CCCCCC"
    , style "min-height" "100vh"
    , style "height" "auto"
    , style "width" "100vw"
    , style "padding" "2ch"
    , style "box-sizing" "border-box"
    , style "font-family" "mono"
    , style "white-space" "pre-wrap"
    , style "word-break" "break-all"
    ]
    [ text <| "Opening Advent calendar door " ++ day ++ " =\n"
    , text <| "  { part1 = " ++ Debug.toString part1 ++ "\n"
    , text <| "  , part2 = " ++ Debug.toString part2 ++ "\n"
    , text <| "  }"
    ]

part1 = input
  |> filter (isSafe << diffs)
  |> length

part2 = input
  |> filter (
    let
      oneGaps l = case l of
        x::xs -> xs :: map ((::) x) (oneGaps xs)
        [] -> []
    in any (isSafe << diffs) << oneGaps
  )
  |> length

isSafe ds =
  all (\d -> -3 <= d && d <= -1) ds
  || all (\d -> 1 <= d && d <= 3) ds

diffs xs = map2 (-) xs (drop 1 xs)

input : List (List Int)
input =
  let
    spaces = chompWhile (\c -> c == ' ')
    linebreak = oneOf [symbol "\n", symbol "\r\n"]
    line_parser =
      Parser.loop [] (\stack ->
        oneOf
          [ succeed (\x -> Loop (x :: stack))
              |= int
              |. spaces
          , succeed ()
              |> Parser.map (\_ -> Done (reverse stack))
          ]
      )
    txt_parser =
      Parser.loop [] (\stack ->
        oneOf
          [ succeed (\x -> Loop (x :: stack))
              |= line_parser
              |. linebreak
          , succeed ()
              |> Parser.map (\_ -> Done (reverse stack))
          ]
      )
  in
  Result.withDefault [] <| Parser.run txt_parser <| txt

day = "02"

txtExample = """7 6 4 2 1
1 2 7 8 9
9 7 6 2 1
1 3 2 4 5
8 6 4 4 1
1 3 6 7 9
"""

txt = """"""
