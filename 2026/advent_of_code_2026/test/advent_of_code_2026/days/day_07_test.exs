defmodule AdventOfCode2026.Days.Day07Test do
  use AdventOfCode2026.DayCase, async: true

  @part1_examples [
    {"""
     A is at 10606,13707
     B is +17,-161 from A
     C is -91,+60 from D
     E is at 10379,13888
     G is +0,-0 from H
     SHOVEL is between F and C
     F is at 9960,13817
     D is between E and B
     """, "10185,13797"}
  ]

  @part2_examples []

  for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
    test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == "12663,19080")

  for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
    test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == "17132,18989")
end
