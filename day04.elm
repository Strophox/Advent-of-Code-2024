import List exposing (..)
import Html exposing (div, text, pre)
import Html.Attributes exposing (style)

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
    count_quarter =
        let
        isXMAS x m a s = [x,m,a,s] == ['X','M','A','S']
        zipNext4With fun4 list = map4 fun4 (drop 0 list) (drop 1 list) (drop 2 list) (drop 3 list)
        horizontal_matches = map (length << filter identity << zipNext4With isXMAS)
        diagonal_matches =
            zipNext4With
            (\xs ys zs ws ->
                length <| filter identity <| map4 isXMAS (drop 0 xs) (drop 1 ys) (drop 2 zs) (drop 3 ws)
            )
        in phi (psi (+) sum) horizontal_matches diagonal_matches
    rotate m = case m of
        [] -> []
        [xs] -> map singleton (reverse xs)
        xs::xss -> map2 (::) (reverse xs) (rotate xss)
    in
    count_quarter input
    + count_quarter (rotate <| input)
    + count_quarter (rotate <| rotate <| input)
    + count_quarter (rotate <| rotate <| rotate <| input)

psi : (b -> b -> z) -> (a -> b) -> a -> a -> z
psi o f x y = o (f x) (f y)

phi : (b -> d -> z) -> (a -> b) -> (a -> d) -> a -> z
phi o f g x = o (f x) (g x)

{- COMBINATORY FUN
Redundancy:
count_quarter matrix = sum (horizontal_matches matrix) + sum (diagonal_matches matrix)
                     = (+) (sum (horizontal_matches matrix) (sum (diagonal_matches matrix))

weird op t f g x = op (t (f x)) (t (g x))
                 = psi op t (f x) (g x)
                 = phi (psi op t) f g x

Redudancy removed: 😄
count_quarter = phi (psi (+) sum) horizontal_matches diagonal_matches
-}

part2 = input

input : List (List Char)
input = map String.toList <| String.lines <| txtExample

day = "04"

txtExample = """MMMSXXMASM
MSAMXMSMSA
AMXSXMAAMM
MSAMASMSMX
XMASAMXAMM
XXAMMXXAMA
SMSMSASXSS
SAXAMASAAA
MAMMMXMMMM
MXMXAXMASX"""

txt = """"""
