#!/usr/bin/env elixir

dir =
  case System.argv() do
    ["1" | _] -> :desc
    ["2" | _] -> :asc
  end

IO.stream()
|> Enum.frequencies()
|> Enum.sort_by(&elem(&1, 1), dir)
|> Enum.map(fn {val, _} ->
  val
  |> String.trim()
  |> String.to_integer()
end)
|> Enum.take(3)
|> Enum.product()
|> IO.puts()
