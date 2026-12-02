defmodule AdventOfCode2026.Days.Day02 do
  use AdventOfCode2026.Day

  @index ~c"roygbv" |> Enum.with_index() |> Map.new()

  @impl true
  def part1(input) do
    steps = instructions(input)

    Enum.zip([?r | steps], steps)
    |> Enum.sum_by(fn {from, to} -> distance(from, to) end)
  end

  @impl true
  def part2(input) do
    part1(maximize_distance(?r, instructions(input)))
  end

  defp instructions(input) when is_list(input) do
    input
  end

  defp instructions(input) do
    input |> String.trim() |> String.to_charlist()
  end

  defp distance(from, to) do
    rem(@index[to] - @index[from] + 5, 6) + 1
  end

  defp maximize_distance(_, []), do: []

  defp maximize_distance(from, remaining_steps) do
    next_step = Enum.max_by(remaining_steps, fn to -> distance(from, to) end)
    remaining_steps = List.delete(remaining_steps, next_step)
    [next_step | maximize_distance(next_step, remaining_steps)]
  end
end
