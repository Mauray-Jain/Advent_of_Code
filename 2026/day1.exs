defmodule Day1 do
    def parse(path) do
        path
        |> File.read!()
        |> String.split("\n", trim: true)
        |> Enum.map(&(&1 |> String.trim() |> String.to_integer()))
    end

    def dostuff(l, order) do
        l
        |> Enum.frequencies()
        |> Enum.sort_by(&elem(&1, 1), order)
        |> Enum.take(3)
        |> Enum.map(fn {n, _} -> n end)
        |> Enum.product()
    end
end

l = Day1.parse("inp.txt")
IO.puts("p1: #{Day1.dostuff(l, :desc)}")
IO.puts("p2: #{Day1.dostuff(l, :asc)}")
