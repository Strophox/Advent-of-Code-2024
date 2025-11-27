import List exposing (..)
import Html exposing (div, text, pre)
import Html.Attributes exposing (style)
import Parser exposing ((|.), (|=), succeed, int, symbol, chompIf, oneOf, Step(..), backtrackable)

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

part1 =
  let
    input_parser =
      Parser.loop 0 (\acc ->
        oneOf
          [ backtrackable (
            succeed (\x y -> Loop (x * y + acc))
              |. symbol "mul("
              |= int
              |. symbol ","
              |= int
              |. symbol ")"
            )
          , succeed (Loop acc)
            |. chompIf (always True)
          , succeed ()
            |> Parser.map (\_ -> Done acc)
          ]
      )
  in
  Result.withDefault -1 <| Parser.run input_parser <| input

part2 =
  let
    input_parser =
      Parser.loop (0, True) (\(acc, enabled) ->
        oneOf
          [ backtrackable (
            succeed (\x y -> Loop (if enabled then x * y + acc else acc, enabled))
              |. symbol "mul("
              |= int
              |. symbol ","
              |= int
              |. symbol ")"
            )
          , succeed (Loop (acc, False))
            |. symbol "don't"
          , succeed (Loop (acc, True))
            |. symbol "do"
          , succeed (Loop (acc, enabled))
            |. chompIf (always True)
          , succeed ()
            |> Parser.map (\_ -> Done acc)
          ]
      )
  in
  Result.withDefault -1 <| Parser.run input_parser <| input

{- Old solution:
type Instruction = Mul Int Int | Enable Bool

part2 =
  let
    input_parser =
      Parser.loop [] (\stack ->
        oneOf
          [ backtrackable (
            succeed (\x y -> Loop (Mul x y :: stack))
              |. symbol "mul("
              |= int
              |. symbol ","
              |= int
              |. symbol ")"
            )
          , succeed (Loop (Enable False :: stack))
            |. symbol "don't"
          , succeed (Loop (Enable True :: stack))
            |. symbol "do"
          , succeed (Loop stack)
            |. chompIf (always True)
          , succeed ()
            |> Parser.map (\_ -> Done (reverse stack))
          ]
      )
    instructions = Result.withDefault [] <| Parser.run input_parser <| input
  in
  instructions
    |> foldl
      (\instr (acc, enabled) -> case instr of
        Mul x y -> if enabled
          then (x * y + acc, enabled)
          else (acc, enabled)
        Enable b -> (acc, b)
      )
      (0, True)
    |> Tuple.first
-}

input : String
input = txt

day = "03"

txtExample = """xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))
"""

txtExample2 = """xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))
"""

txt = """"""
