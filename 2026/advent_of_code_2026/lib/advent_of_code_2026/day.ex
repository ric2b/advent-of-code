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

  def file_input(day), do: File.read(input_path(day))

  def file_input!(day), do: File.read!(input_path(day))

  defp input_path(day) do
    Application.app_dir(:advent_of_code_2026, "priv/inputs/day_#{pad(day)}.txt")
  end

  def lines(input) do
    String.split(input, ["\r\n", "\n"], trim: true)
  end

  def all do
    for day <- 1..12, do: {day, status(day)}
  end

  def status(day) do
    module = module(day)

    cond do
      not Code.ensure_loaded?(module) -> :locked
      function_exported?(module, :part2, 1) -> :two_stars
      function_exported?(module, :part1, 1) -> :one_star
      true -> :locked
    end
  end

  def module(day), do: Module.concat(AdventOfCode2026.Days, "Day" <> pad(day))

  defp pad(day), do: day |> Integer.to_string() |> String.pad_leading(2, "0")

  def parse_day(string) do
    case Integer.parse(string) do
      {day, ""} when day in 1..12 -> {:ok, day}
      _ -> :error
    end
  end
end
