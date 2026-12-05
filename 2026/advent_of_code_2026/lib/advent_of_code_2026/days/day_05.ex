defmodule AdventOfCode2026.Days.Day05 do
  use AdventOfCode2026.Day

  @patterns [
    {:append, ~r/\[(?<a>\d+)\]/},
    {:multiply, ~r/\[\*(?<a>\d+)\]/},
    {:divide, ~r/\[\/(?<a>\d+)\]/},
    {:replace, ~r/\[(?<a>\d+)->(?<b>\d+)\]/},
    {:oct, ~r/\[oct\]/},
    {:bksp, ~r/\[bksp\]/}
  ]

  def part0(input) do
    input
    |> parse_buttons()
    |> fancy_microwave()
  end

  @impl true
  def part1(input) do
    input
    |> parse_buttons()
    |> permute_with_rep(3)
    |> Enum.map(&fancy_microwave/1)
    |> Enum.map(&String.to_integer/1)
    |> Enum.uniq()
    |> Enum.sum()
  end

  @impl true
  def part2(input) do
    input
    |> parse_buttons()
    |> reachable_screens()
    |> Enum.map(&String.to_integer/1)
    |> Enum.sum()
  end

  defp reachable_screens(buttons, known_screens \\ MapSet.new(["0"])) do
    reached =
      for screen <- known_screens,
          button <- buttons,
          into: known_screens do
        press(button, screen)
      end

    if reached == known_screens,
      do: known_screens,
      else: reachable_screens(buttons, reached)
  end

  defp permute_with_rep(_list, 0), do: [[]]

  defp permute_with_rep(list, n) when n > 0 do
    for h <- list, t <- permute_with_rep(list, n - 1), do: [h | t]
  end

  # defp permute(_list, 0), do: [[]]
  # defp permute(list, n) when n > 0 do
  #   for h <- list,
  #       t <- permute(list -- [h], n - 1),
  #     do: [h | t]
  # end

  defp fancy_microwave(button_presses, initial_screen \\ "0") do
    Enum.reduce(button_presses, initial_screen, &press/2)
  end

  defp press(button, screen) do
    raw_press(button, screen)
    |> then(fn out -> if String.length(out) <= 4, do: out, else: screen end)
  end

  defp raw_press({:append, a}, "0"), do: a
  defp raw_press({:append, a}, screen), do: screen <> a
  defp raw_press({:multiply, a}, screen), do: to_string(String.to_integer(screen) * String.to_integer(a))
  defp raw_press({:divide, a}, screen), do: to_string(div(String.to_integer(screen), String.to_integer(a)))
  defp raw_press({:replace, a, b}, screen), do: String.replace(screen, a, b)
  defp raw_press({:oct}, screen), do: screen |> String.to_integer() |> Integer.to_string(8)
  defp raw_press({:bksp}, <<_digit>>), do: "0"
  defp raw_press({:bksp}, screen), do: String.slice(screen, 0..-2//1)

  defp parse_buttons(input) do
    input
    |> String.split(" ")
    |> Enum.map(&parse_button/1)
  end

  defp parse_button(raw_button) do
    Enum.find_value(@patterns, fn {name, regex} ->
      case Regex.named_captures(regex, raw_button) do
        nil -> nil
        %{"a" => a, "b" => b} -> {name, a, b}
        %{"a" => a} -> {name, a}
        %{} -> {name}
      end
    end)
  end
end
