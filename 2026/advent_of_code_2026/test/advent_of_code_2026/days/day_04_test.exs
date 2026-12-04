defmodule AdventOfCode2026.Days.Day04Test do
  use AdventOfCode2026.DayCase, async: true

  @part1_examples [
    {"""
     rgbrgbrgbr
     ?rv
     o??v???y
     ??bg?v??
     ??b?????
     ???
     """, 16}
  ]

  @part2_examples [
    {"""
     rro??
     ?g
     ?g???
     ??r?????
     ??g?
     ??
     yy?v?o
     ???v
     b?g??
     ?y??v?or
     ????r?o
     ??
     ?????
     ?r??v?r
     """, 16}
  ]

  for {{input, expected}, i} <- Enum.with_index(@part1_examples, 1) do
    test "part 1 example #{i}", do: assert(Solution.part1(unquote(input)) == unquote(expected))
  end

  test "part 1", do: assert(Solution.part1(file_input!()) == 8221)

  for {{input, expected}, i} <- Enum.with_index(@part2_examples, 1) do
    test "part 2 example #{i}", do: assert(Solution.part2(unquote(input)) == unquote(expected))
  end

  test "part 2", do: assert(Solution.part2(file_input!()) == 1837)
end
