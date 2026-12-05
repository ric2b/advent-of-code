defmodule AdventOfCode2026.Days.Day05Test do
  use AdventOfCode2026.DayCase, async: true

  @part0_examples [
    {"", "0"},
    {"[9] [oct] [bksp]", "1"},
    {"[9] [/2] [/2]", "2"},
    {"[9] [/2]", "4"},
    {"[9] [oct] [/2]", "5"},
    {"[9] [*9] [bksp]", "8"},
    {"[9]", "9"},
    {"[9] [oct]", "11"},
    {"[9] [oct] [oct]", "13"},
    {"[9] [/2] [*9]", "36"},
    {"[9] [*9] [/2]", "40"},
    {"[9] [9] [/2]", "49"},
    {"[9] [*9]", "81"},
    {"[9] [*9] [1->9]", "89"},
    {"[9] [9]", "99"},
    {"[9] [oct] [9]", "119"},
    {"[9] [*9] [oct]", "121"},
    {"[9] [9] [oct]", "143"},
    {"[9] [*9] [*9]", "729"},
    {"[9] [*9] [9]", "819"},
    {"[9] [9] [*9]", "891"},
    {"[9] [9] [9]", "999"}
  ]

  for {{input, expected}, i} <- Enum.with_index(@part0_examples, 1) do
    test "part 0 example #{i}", do: assert(Solution.part0(unquote(input)) == unquote(expected))
  end

  @part1_examples [
    {"[9] [*9] [/2] [1->9] [oct] [bksp]", 4268}
  ]

  @part2_examples [
    {"[9] [*9] [/2] [1->9] [oct] [bksp]", 35_332_647}
  ]

  for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
    test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == 18957)

  for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
    test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == 40_767_683)
end
