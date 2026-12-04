#!/usr/bin/env elixir

trees =
  IO.stream(1)
  |> Stream.transform({0, 0}, fn
    ".", {r, c} -> {[], {r, c + 1}}
    "\n", {r, _} -> {[], {r + 1, 0}}
    "#", {r, c} -> {[{r, c}], {r, c + 1}}
  end)
  |> MapSet.new()

for {r1, c1} = a <- trees,
    {r2, c2} = b <- trees,
    a != b and r1 <= r2 and c1 < c2,
    dh = c2 - c1,
    dv = r2 - r1,
    MapSet.member?(trees, {r1 + dh, c1 - dv}) and MapSet.member?(trees, {r2 + dh, c2 - dv}),
    reduce: 0 do
  sum -> sum + 1
end
|> IO.puts()
