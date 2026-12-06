#!/usr/bin/env elixir

defmodule Buttons do
  def read("oct"), do: :oct
  def read("bksp"), do: :bksp
  def read("*" <> n), do: {:*, String.to_integer(n)}
  def read("/" <> n), do: {:/, String.to_integer(n)}

  def read(other) do
    case String.split(other, "->") do
      [a] -> String.to_integer(a)
      [a, b] -> {a, b}
    end
  end

  def apply(:oct, n), do: n |> Integer.to_string(8) |> String.to_integer()
  def apply(:bksp, n), do: div(n, 10)
  def apply({:*, x}, n), do: n * x
  def apply({:/, x}, n), do: div(n, x)
  def apply({a, b}, n), do: "#{n}" |> String.replace(a, b) |> String.to_integer()
  def apply(x, n), do: n * 10 + x
end

buttons =
  IO.read(:line)
  |> String.trim()
  |> String.split(~r/[\[\] ]/, trim: true)
  |> Enum.map(&Buttons.read/1)

button_press_results =
  Stream.iterate([0], fn last ->
    last
    |> Enum.flat_map(fn start ->
      buttons
      |> Enum.map(fn n ->
        result = Buttons.apply(n, start)

        if result > 9999 do
          start
        else
          result
        end
      end)
      |> Enum.uniq()
    end)
    |> Enum.uniq()
  end)

part_1_task =
  Task.async(fn ->
    button_press_results
    |> Enum.take(4)
    |> Enum.reduce(MapSet.new(), &MapSet.union(&2, MapSet.new(&1)))
    |> Enum.sum()
  end)

part_2_task =
  Task.async(fn ->
    button_press_sets = Stream.map(button_press_results, &MapSet.new/1)

    button_press_sets
    |> Stream.zip(Stream.drop(button_press_sets, 1))
    |> Stream.drop_while(fn {a, b} ->
      MapSet.size(a) != MapSet.size(b)
    end)
    |> Stream.map(&elem(&1, 0))
    |> Enum.at(0)
    |> Enum.sum()
  end)

[part_1, part_2] = Task.await_many([part_1_task, part_2_task])

IO.puts("Part 1: #{part_1}")
IO.puts("Part 2: #{part_2}")
