defmodule AdventOfCode2026.Days.Day06 do
  use AdventOfCode2026.Day

  @impl true
  def part1(input) do
    input
    |> lines()
    |> Enum.map(&parse_connections/1)
    |> build_map()
    |> find_center()
  end

  @impl true
  def part2(input) do
    input
    |> lines()
    |> Enum.map(&parse_connections/1)
    |> build_map()
    |> build_grids()
    |> Enum.find_value(&matches_known?/1)
    |> then(fn {grid, offset} ->
      {x, y} = add(to_coordinates(grid)[2026], offset)
      "#{x},#{y}"
    end)
  end

  defp matches_known?(grid) do
    known_coordinates = %{1 => {47, 30}, 2 => {29, 59}, 3 => {56, 35}}
    grid_coordinates = to_coordinates(grid)
    offset = sub(known_coordinates[1], grid_coordinates[1])

    if Enum.all?(known_coordinates, fn {light, coordinates} -> add(grid_coordinates[light], offset) == coordinates end),
      do: {grid, offset}
  end

  defp sub({ax, ay}, {bx, by}), do: {ax - bx, ay - by}
  defp add({ax, ay}, {bx, by}), do: {ax + bx, ay + by}

  defp to_coordinates(grid) do
    for {row, i} <- Enum.with_index(grid),
        {light, j} <- Enum.with_index(row),
        into: Map.new(),
        do: {light, {i, j}}
  end

  defp build_grids(graph) do
    for corner <- corners(graph),
        second <- graph[corner],
        do: build_grid(graph, corner, second)
  end

  defp build_grid(graph, corner, second) do
    side = graph |> map_size() |> :math.sqrt() |> trunc()
    perimeter = perimeter_lights(graph)

    first_row =
      {corner, second}
      |> Stream.iterate(fn {previous, current} ->
        next = Enum.find(graph[current], fn neighbor -> neighbor in perimeter and neighbor != previous end)
        {current, next}
      end)
      |> Enum.take(side)
      |> Enum.map(&elem(&1, 0))

    {[], first_row}
    |> Stream.iterate(fn {previous_row, row} -> {row, next_row(graph, previous_row, row)} end)
    |> Enum.take(side)
    |> Enum.map(fn {_previous_row, row} -> row end)
  end

  defp next_row(graph, previous_row, row) do
    placed = MapSet.new(previous_row ++ row)

    Enum.map(row, fn light ->
      [below] =
        for neighbor <- graph[light],
            neighbor not in placed,
            do: neighbor

      below
    end)
  end

  defp corners(graph), do: for({light, neighbors} <- graph, MapSet.size(neighbors) == 2, do: light)

  defp find_center(graph) when map_size(graph) == 1, do: graph |> Map.keys() |> hd()
  defp find_center(graph), do: graph |> drop_perimeter() |> find_center()

  defp perimeter_lights(graph) do
    for {light, neighbors} <- graph,
        MapSet.size(neighbors) < 4,
        into: MapSet.new(),
        do: light
  end

  defp drop_perimeter(graph) do
    perimeter = perimeter_lights(graph)

    for {light, neighbors} <- graph,
        light not in perimeter,
        into: Map.new(),
        do: {light, MapSet.difference(neighbors, perimeter)}
  end

  defp build_map(connections) do
    for {light, neighbors} <- connections,
        neighbor <- neighbors,
        {a, b} <- [{light, neighbor}, {neighbor, light}],
        reduce: %{} do
      graph -> Map.update(graph, a, MapSet.new([b]), &MapSet.put(&1, b))
    end
  end

  defp parse_connections(line) do
    [id | neighbors] = line |> String.split(["-", ","]) |> Enum.map(&String.to_integer/1)
    {id, neighbors}
  end
end
