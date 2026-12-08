defmodule AdventOfCode2026.Days.Day06Test do
  use AdventOfCode2026.DayCase, async: true

  @part1_examples [
    {"""
     7-8
     6-9,8
     1-4,6
     5-7,6,2
     9-2,4
     3-1
     8-3
     """, 6}
  ]

  @part2_examples []

  for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
    test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == 1142)

  for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
    test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == "35,57")
end
