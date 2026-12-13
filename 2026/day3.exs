defmodule Day3 do
    def parse(path) do
        sl = path
            |> File.read!()
            |> String.split("\n", trim: true)

        for { x, i } <- Enum.with_index(sl),
            { "#", j } <- x |> String.graphemes() |> Enum.with_index(),
            into: MapSet.new([])
        do
            { i, j }
        end
    end

    def part1(trees) do
        trees
        |> Enum.group_by(&elem(&1, 0))
        |> Enum.reduce(0, fn { r, l }, acc ->
            for { _, i } <- l,
                { _, j } <- l,
                j > i,
                MapSet.member?(trees, { r + j - i, i }),
                MapSet.member?(trees, { r + j - i, j })
            do
                1
            end
            |> Enum.sum()
            |> Kernel.+(acc)
        end)
    end

    def part2(trees) do
        for { r1, c1 } <- trees,
            { r2, c2 } <- trees,
            dr = r2 - r1,
            dc = c2 - c1,
            dr >= 0,
            dc > 0,
            MapSet.member?(trees, { r1 - dc, c1 + dr }),
            MapSet.member?(trees, { r2 - dc, c2 + dr }),
            reduce: 0
        do
            acc -> acc + 1
        end
    end
end

inp = Day3.parse("inp.txt")
IO.puts("p1: #{Day3.part1(inp)}")
IO.puts("p2: #{Day3.part2(inp)}")
