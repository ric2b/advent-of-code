defmodule AdventOfCode2026.Days.Day08 do
  use AdventOfCode2026.Day

  @impl true
  def part1(input) do
    {seed, start, length} = parse_parameters(input)
    target_length = start + length

    Enum.reduce_while(Stream.from_index(1), seed, fn n, string ->
      if String.length(string) < target_length do
        {:cont, round(string, n)}
      else
        {:halt, String.slice(string, start - 1, length)}
      end
    end)
  end

  @impl true
  def part2(input) do
    {seed, base_start, length} = parse_parameters(input)
    start = 100_000_000_000_000 + base_start

    Enum.map(0..(length - 1), fn n -> letter(seed, start + n) end)
    |> Enum.join()
  end

  defp letter(seed, n) when n <= byte_size(seed), do: String.at(seed, n - 1)

  defp letter(seed, n) do
    offset = n - byte_size(seed)
    step = ceil((:math.sqrt(8 * offset + 1) - 1) / 2)
    pos = offset - div(step * (step - 1), 2)

    letter(seed, step * 2 - pos)
  end

  defp round(string, n), do: string <> (string |> String.slice(n - 1, n) |> String.reverse())

  defp parse_parameters(raw_input) do
    case Regex.named_captures(
           ~r/Seed\: (?<seed>\w+)\nPassword start\: (?<start>\d+)\nPassword length\: (?<length>\d+)/,
           raw_input
         ) do
      %{"seed" => seed, "start" => start, "length" => length} ->
        {seed, String.to_integer(start), String.to_integer(length)}

      nil ->
        nil
    end
  end
end
