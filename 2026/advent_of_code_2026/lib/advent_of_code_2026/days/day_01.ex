defmodule AdventOfCode2026.Days.Day01 do
  use AdventOfCode2026.Day

  @impl true
  def part1(input) do
    top_3_product(input, :desc)
  end

  @impl true
  def part2(input) do
    top_3_product(input, :asc)
  end

  defp top_3_product(input, sort_order) do
    input
    |> lines()
    |> Enum.map(&String.to_integer/1)
    |> Enum.frequencies()
    |> Enum.sort_by(&elem(&1, 1), sort_order)
    |> Enum.take(3)
    |> Enum.map(fn {value, _count} -> value end)
    |> Enum.product()
  end
end
