#!/usr/bin/env elixir

colors = ~w[r o y g b v]
pattern = Stream.cycle(colors)

distances =
  for l <- colors, r <- colors, into: %{} do
    key = {l, r}

    dist =
      if l == r do
        6
      else
        pattern
        |> Stream.drop_while(&(&1 != l))
        |> Stream.take_while(&(&1 != r))
        |> Enum.count()
      end

    {key, dist}
  end

positions =
  colors
  |> Enum.take(1)
  |> Enum.concat(
    colors
    |> Enum.drop(1)
    |> Enum.reverse()
  )
  |> Enum.with_index()
  |> Map.new()

input = IO.stream(:stdio, 1) |> Stream.filter(&(&1 in colors))

program =
  case System.argv() do
    ["1" | _] -> input
    ["2" | _] -> Enum.sort_by(input, &Map.get(positions, &1))
  end

start = Enum.at(colors, 0)

program
|> Stream.transform(start, fn inst, pos ->
  distance = Map.get(distances, {pos, inst}, 0)

  {[distance], inst}
end)
|> Enum.sum()
|> IO.puts()
