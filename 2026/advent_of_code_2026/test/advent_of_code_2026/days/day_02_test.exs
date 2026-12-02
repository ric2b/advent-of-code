defmodule AdventOfCode2026.Days.Day02Test do
  use AdventOfCode2026.DayCase, async: true

  for {program, expected} <- [{"obbvb", 16}, {"roygbv", 11}, {"vbgyor", 30}, {"vvvvvv", 35}] do
    test "part 1 #{program}", do: assert(Solution.part1(unquote(program)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == 3527)

  for {program, expected} <- [
        {"rybryb", 32},
        {"vrvbvg", 33},
        {"groovyyoyo", 55},
        {"roygbvroygbvroygbv", 103}
      ] do
    test "part 2 #{program}", do: assert(Solution.part2(unquote(program)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == 5851)
end
