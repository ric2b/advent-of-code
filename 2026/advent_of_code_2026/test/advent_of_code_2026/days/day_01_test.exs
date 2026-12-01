defmodule AdventOfCode2026.Days.Day01Test do
  use AdventOfCode2026.DayCase, async: true

  @example """
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
  """

  test "part 1 example", do: assert(Solution.part1(@example) == 186_276)
  test "part 1", do: assert(Solution.part1(file_input!()) == 134_626_765)

  test "part 2 example", do: assert(Solution.part2(@example) == 193_050)
  test "part 2", do: assert(Solution.part2(file_input!()) == 220_355_787)
end
