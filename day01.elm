import List exposing (..)
import Html exposing (div, text, pre)
import Html.Attributes exposing (style)
import Parser exposing ((|.), (|=), succeed, int, symbol, spaces, oneOf, Step(..))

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
  |> unzip
  |> Tuple.mapBoth sort sort
  |> \(xs, ys) -> map2 (\x y -> abs (x - y)) xs ys
  |> sum

part2 = input
  |> unzip
  |> \(xs, ys) -> map
    (\x ->
      let occurrences = length (filter (\y -> x==y) ys)
      in x * occurrences
    ) xs
  |> sum

input =
  let
    line_parser =
      succeed Tuple.pair
        |= int
        |. spaces
        |= int
    txt_parser =
      Parser.loop [] (\stack ->
        oneOf
          [ succeed (\x -> Loop (x :: stack))
              |= line_parser
              |. oneOf
                [ symbol "\r\n"
                , succeed ()
                ]
          , succeed ()
              |> Parser.map (\_ -> Done (reverse stack))
          ]
      )
  in
  Result.withDefault [] <| Parser.run txt_parser <| txtExample

day = "01"

txtExample = """3   4
4   3
2   5
1   3
3   9
3   3
"""

txt = """"""
