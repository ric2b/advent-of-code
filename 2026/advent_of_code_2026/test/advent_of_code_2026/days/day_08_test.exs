defmodule AdventOfCode2026.Days.Day08Test do
  use AdventOfCode2026.DayCase, async: true

  @part1_examples [
    {"""
     Seed: abcde
     Password start: 60
     Password length: 8
     """, "dceacbed"}
  ]

  @part2_examples [
    {"""
     Seed: abcde
     Password start: 60
     Password length: 8
     """, "edebcaac"}
  ]

  for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
    test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == "fqphvmkbmfbhvmfq")

  for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
    test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == "mkbqphhbfmkbqpmv")
end
