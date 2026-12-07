defmodule AdventOfCode2026.Days.Day07 do
  use AdventOfCode2026.Day

  @patterns [
    {:at, ~r/(?<id>\w+) is at (?<x>\d+),(?<y>\d+)/},
    {:from, ~r/(?<id>\w+) is (?<dx>[+-]?\d+),(?<dy>[+-]?\d+) from (?<a>\w+)/},
    {:between, ~r/(?<id>\w+) is between (?<a>\w+) and (?<b>\w+)/}
  ]

  @impl true
  def part1(input) do
    input
    |> lines()
    |> Enum.map(&parse_instruction/1)
    |> find_location()
    |> then(fn {x, y} -> "#{x},#{y}" end)
  end

  @impl true
  def part2(input) do
    input
    |> lines()
    |> Enum.map(&parse_instruction/1)
    |> find_location_with_z3("X")
    |> then(fn {x, y} -> "#{x},#{y}" end)
  end

  defp find_location_with_z3(instructions, target) do
    vars = variables(instructions)
    decls = declarations(vars)
    asserts = assertions(instructions)

    script = Enum.join(decls ++ asserts ++ ["(check-sat)", "(get-value (#{target}x #{target}y))"], "\n")
    File.write!("/tmp/day07.smt2", script)
    {out, _} = System.cmd("z3", ["/tmp/day07.smt2"])

    case Regex.scan(~r/\(#{target}[xy] (\d+)\.0\)/, out, capture: :all_but_first) do
      [[x], [y]] -> {String.to_integer(x), String.to_integer(y)}
      _ -> {:error, out}
    end
  end

  defp variables(instructions) do
    Enum.flat_map(instructions, fn
      {:at, t, _, _} -> [t]
      {:from, t, _, _, b} -> [t, b]
      {:between, t, a, b} -> [t, a, b]
    end)
    |> Enum.uniq()
  end

  defp declarations(vars) do
    for v <- vars,
        s <- ["x", "y"],
        do: "(declare-const #{v}#{s} Real)"
  end

  defp assertions(instructions) do
    Enum.flat_map(instructions, fn
      {:at, t, x, y} -> ["(assert (= #{t}x #{n(x)}))", "(assert (= #{t}y #{n(y)}))"]
      {:from, t, dx, dy, b} -> ["(assert (= #{t}x (+ #{b}x #{n(dx)})))", "(assert (= #{t}y (+ #{b}y #{n(dy)})))"]
      {:between, t, a, b} -> ["(assert (= (* 2 #{t}x) (+ #{a}x #{b}x)))", "(assert (= (* 2 #{t}y) (+ #{a}y #{b}y)))"]
    end)
  end

  defp n(i) when i < 0, do: "(- #{-i})"
  defp n(i), do: "#{i}"

  defp find_location(instructions, target \\ "SHOVEL") do
    Enum.find_value(instructions, fn
      {:at, ^target, x, y} ->
        {x, y}

      {:from, ^target, dx, dy, b} ->
        {x, y} = find_location(instructions, b)
        {x + dx, y + dy}

      {:between, ^target, a, b} ->
        {ax, ay} = find_location(instructions, a)
        {bx, by} = find_location(instructions, b)
        {div(ax + bx, 2), div(ay + by, 2)}

      _nil ->
        nil
    end)
  end

  defp parse_instruction(raw_instruction) do
    Enum.find_value(@patterns, fn {name, regex} ->
      case Regex.named_captures(regex, raw_instruction) do
        %{"id" => id, "x" => x, "y" => y} -> {name, id, String.to_integer(x), String.to_integer(y)}
        %{"id" => id, "dx" => dx, "dy" => dy, "a" => a} -> {name, id, String.to_integer(dx), String.to_integer(dy), a}
        %{"id" => id, "a" => a, "b" => b} -> {name, id, a, b}
        nil -> nil
      end
    end)
  end
end
