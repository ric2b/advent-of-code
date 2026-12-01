defmodule AdventOfCode2026.DayCase do
  use ExUnit.CaseTemplate

  using do
    namespace = __CALLER__.module |> Module.split() |> Enum.drop(-1)
    day_name = __CALLER__.module |> Module.split() |> List.last() |> String.trim_trailing("Test")
    "Day" <> digits = day_name
    day = String.to_integer(digits)

    quote do
      alias AdventOfCode2026.Day
      alias unquote(Module.concat(namespace ++ [day_name])), as: Solution

      defp file_input!, do: Day.file_input!(unquote(day))
    end
  end
end
