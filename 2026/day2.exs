defmodule Day2 do
    @map ~c"roygbv"
    @len length(@map)
    @pos @map |> Enum.with_index() |> Map.new()
    @p2map ~c"rvbgyo"

    def parse(path) do
        path
        |> File.read!()
        |> String.trim()
        |> String.to_charlist()
    end

    def dist(a, b) do
        case Integer.mod(@pos[b] - @pos[a], @len) do
            0 -> @len
            d -> d
        end
    end

    def part1(cl) do
        [?r | cl]
        |> Enum.chunk_every(2, 1, :discard)
        |> Enum.map(fn [a, b] -> dist(a, b) end)
        |> Enum.sum()
    end

    def part2(cl) do
        freq = Enum.frequencies(cl)
        @p2map
        # walk the reversed map and duplicate the colour frequency times
        |> Enum.flat_map(
            &List.duplicate(&1, Map.get(freq, &1, 0))
        )
        |> part1()
    end
end

inp = Day2.parse("inp.txt")
IO.puts("p1: #{Day2.part1(inp)}")
IO.puts("p2: #{Day2.part2(inp)}")
