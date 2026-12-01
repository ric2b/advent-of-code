defmodule AdventOfCode2026.Day do
  @callback part1(input :: String.t()) :: term()
  @callback part2(input :: String.t()) :: term()
  @optional_callbacks part2: 1

  defmacro __using__(_opts) do
    quote do
      @behaviour unquote(__MODULE__)
      import unquote(__MODULE__), only: [lines: 1]
    end
  end

  def file_input!(day) do
    padded_day = day |> Integer.to_string() |> String.pad_leading(2, "0")
    path = Application.app_dir(:advent_of_code_2026, "priv/inputs/day_#{padded_day}.txt")
    File.read!(path)
  end

  def lines(input) do
    String.split(input, ["\r\n", "\n"], trim: true)
  end

  # your functions:
  # all/0        -> [{1, status}, ..., {12, status}]
  # status/1     -> :locked | :one_star | :two_stars
  # module/1     -> AdventOfCode2026.Days.Day01 for 1
  # parse_day/1  -> {:ok, 1} | :error   (from the "1" in the URL)
end
