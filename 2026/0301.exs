#!/usr/bin/env elixir

trees =
  IO.stream(1)
  |> Stream.transform({0, 0}, fn
    ".", {r, c} -> {[], {r, c + 1}}
    "\n", {r, _} -> {[], {r + 1, 0}}
    "#", {r, c} -> {[{r, c}], {r, c + 1}}
  end)
  |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))

squares =
  for {r, row} <- trees,
      {a, i} <- Enum.with_index(row, 1),
      b <- row |> Enum.drop(i),
      sibling_row = List.wrap(trees[r + b - a]),
      a in sibling_row and b in sibling_row,
      reduce: 0 do
    sum -> sum + 1
  end

IO.puts(squares)
