defmodule Mix.Tasks.Aoc.Gen.Day do
  @shortdoc "Generates the solution, test and input files for a day"

  @moduledoc """
  Generates the solution, test and empty input files for a day.

      mix aoc.gen.day 3
  """

  use Mix.Task

  import Mix.Generator

  alias AdventOfCode2026.Day

  @requirements ["compile"]

  @impl true
  def run([day_arg]) do
    case Day.parse_day(day_arg) do
      {:ok, day} -> generate(day)
      :error -> Mix.raise("Expected a day between 1 and 12, got: #{day_arg}")
    end
  end

  def run(_args), do: Mix.raise("Usage: mix aoc.gen.day DAY")

  defp generate(day) do
    name = "day_" <> String.pad_leading(Integer.to_string(day), 2, "0")
    assigns = [module: inspect(Day.module(day))]

    create_file("lib/advent_of_code_2026/days/#{name}.ex", solution_template(assigns))
    create_file("test/advent_of_code_2026/days/#{name}_test.exs", test_template(assigns))
    create_file("priv/inputs/#{name}.txt", "")
  end

  embed_template(:solution, ~S"""
  defmodule <%= @module %> do
    use AdventOfCode2026.Day

    @impl true
    def part1(input) do
    end

    @impl true
    def part2(_input) do
    end
  end
  """)

  embed_template(:test, ~S"""
  defmodule <%= @module %>Test do
    use AdventOfCode2026.DayCase, async: true

    @part1_examples [
      # {"example input", expected}
    ]

    @part2_examples []

    for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
      test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
    end

    # test "part 1", do: assert(Solution.part1(file_input!()) == nil)

    for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
      test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
    end

    # test "part 2", do: assert(Solution.part2(file_input!()) == nil)
  end
  """)
end
