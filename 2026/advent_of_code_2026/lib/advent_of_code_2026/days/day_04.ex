defmodule AdventOfCode2026.Days.Day04 do
  use AdventOfCode2026.Day

  @impl true
  def part1(input) do
    input
    |> lines()
    |> Enum.map(&String.to_charlist/1)
    |> Enum.sum_by(fn target_barcode ->
      shortest(
        fn pattern -> matches_barcode?(target_barcode, pattern) end,
        fn pattern -> valid_pattern?(target_barcode, pattern) end
      )
      |> length()
    end)
  end

  @impl true
  def part2(input) do
    input
    |> lines()
    |> Enum.join()
    |> String.to_charlist()
    |> min_length()
  end

  @colors ~c"roygbv"

  defp matches_barcode?(target_barcode, pattern) do
    pattern != [] and
      Enum.zip(target_barcode, Stream.cycle(pattern))
      |> Enum.all?(fn {t, c} -> fits?(t, c) end)
  end

  defp valid_pattern?(target_barcode, pattern) do
    Enum.zip(target_barcode, pattern)
    |> Enum.all?(fn {t, c} -> fits?(t, c) end)
  end

  defp fits?(??, _color), do: true
  defp fits?(color, color), do: true
  defp fits?(_target, _color), do: false

  defp shortest(goal?, valid?) do
    search([[]], goal?, valid?)
  end

  defp search([], _goal?, _valid?), do: nil

  defp search(layer, goal?, valid?) do
    case Enum.find(layer, goal?) do
      nil -> layer |> next_layer(valid?) |> search(goal?, valid?)
      path -> path
    end
  end

  defp next_layer(layer, valid?) do
    for path <- layer, color <- @colors, next = path ++ [color], valid?.(next), do: next
  end

  # part 2

  defp min_length(barcode) do
    Enum.find(1..length(barcode), &fits_length?(barcode, &1))
  end

  defp fits_length?(barcode, pattern_length) do
    Enum.all?(0..(pattern_length - 1), fn offset ->
      barcode
      |> Enum.drop(offset)
      |> Enum.take_every(pattern_length)
      |> Enum.reject(&(&1 == ??))
      |> Enum.uniq()
      |> length() <= 1
    end)
  end
end
