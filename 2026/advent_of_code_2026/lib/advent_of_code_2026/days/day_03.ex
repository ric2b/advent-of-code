defmodule AdventOfCode2026.Days.Day03 do
  use AdventOfCode2026.Day

  @impl true
  def part1(input) do
    trees = trees(input)
    size = input |> lines() |> length()

    squares =
      for {r, c} <- trees,
          d <- 1..size,
          {r, c + d} in trees and {r + d, c} in trees and {r + d, c + d} in trees,
          do: {r, c, d}

    length(squares)
  end

  @impl true
  def part2(input) do
    trees = trees(input)
    size = input |> lines() |> length()

    squares =
      for a <- trees,
          s <- 1..size,
          i <- 0..(s - 1),
          side = {i, s - i},
          b = add_vector(a, side),
          b in trees,
          c = add_vector(b, turn_90(side)),
          c in trees,
          d = add_vector(c, turn_90(turn_90(side))),
          d in trees,
          do: {a, side}

    length(squares)
  end

  defp add_vector({r, c}, {dr, dc}), do: {r + dr, c + dc}

  defp turn_90({dr, dc}), do: {dc, -dr}

  defp trees(input) do
    for {line, r} <- Enum.with_index(lines(input)),
        {?#, c} <- Enum.with_index(String.to_charlist(line)),
        into: MapSet.new(),
        do: {r, c}
  end
end
