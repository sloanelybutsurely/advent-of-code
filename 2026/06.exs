#!/usr/bin/env elixir

defmodule Day6 do
  def run(stream \\ IO.stream()) do
    graph = read_graph(stream)

    part_1_task = Task.async(fn -> part_1(graph) end)
    part_1 = Task.await(part_1_task)

    IO.puts("Part 1: #{part_1}")
  end

  def read_graph(stream) do
    stream
    |> Stream.map(&String.trim/1)
    |> Stream.map(fn line ->
      [a, xs] = String.split(line, "-", parts: 2)

      {String.to_integer(a),
       xs
       |> String.split(",")
       |> Enum.map(&String.to_integer/1)}
    end)
    |> Enum.reduce(%{}, fn {a, bs}, graph ->
      Enum.reduce(bs, graph, fn b, graph ->
        graph
        |> Map.update(a, [b], &[b | &1])
        |> Map.update(b, [a], &[a | &1])
      end)
    end)
  end

  defp part_1(graph) do
    graph
    |> Stream.iterate(fn graph ->
      {perimeter, inner} = Enum.split_with(graph, fn {_, neighbors} -> length(neighbors) < 4 end)

      remove = Enum.map(perimeter, &elem(&1, 0))

      inner
      |> Enum.map(fn {n, neighbors} ->
        {n, neighbors -- remove}
      end)
      |> Map.new()
    end)
    |> Stream.drop_while(&(map_size(&1) > 1))
    |> Stream.map(&List.first(Map.keys(&1)))
    |> Enum.at(0)
  end
end

if not IEx.started?(), do: Day6.run()
