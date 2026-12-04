#!/usr/bin/env elixir

defmodule Pattern do
  def shortest_pattern(input) do
    max_size = String.length(input)

    Enum.find(1..max_size, fn size ->
      {pattern, rest} = String.split_at(input, size)

      Pattern.matches?(pattern, rest)
    end)
  end

  def matches?(pattern, str) do
    str
    |> String.split("", trim: true)
    |> matches?(String.split(pattern, "", trim: true), [])
  end

  def matches?([], _, _), do: true
  def matches?(xs, [], path), do: matches?(xs, Enum.reverse(path), [])
  def matches?([c | xs], [c | ys], path), do: matches?(xs, ys, [c | path])
  def matches?(["?" | xs], [c | ys], path), do: matches?(xs, ys, [c | path])
  def matches?([c | xs], ["?" | ys], path), do: matches?(xs, ys, [c | path])
  def matches?(_, _, _), do: false
end

lines =
  IO.stream()
  |> Stream.map(&String.trim/1)
  |> Enum.to_list()

part_1_task =
  Task.async(fn ->
    lines
    |> Stream.map(&Pattern.shortest_pattern/1)
    |> Enum.sum()
  end)

part_2_task =
  Task.async(fn ->
    lines
    |> Enum.join("")
    |> Pattern.shortest_pattern()
  end)

[part_1, part_2] = Task.await_many([part_1_task, part_2_task])

IO.puts("Part 1: #{part_1}")
IO.puts("Part 2: #{part_2}")
