defmodule Day2 do
    def parse(path) do
        path
        |> File.read!()
        |> String.trim()
    end

    def dostuff(<<>>, s, _og, _map) do
        s
    end

    def dostuff(<<ch::utf8, rest::binary>>, s, og, map) do
        dostuff(rest, s + map[og][ch], ch, map)
    end
end

genmap = fn cl ->
    len = byte_size(cl)
    l = for <<b <- cl>>, do: b
    indexed = l |> Enum.with_index()
    for {v1, i} <- indexed, into: %{} do
        {
            v1,
            for {v2, j} <- indexed, into: %{} do
                if i < j do
                    {v2, j - i}
                else
                    {v2, len + j - i}
                end
            end
        }
    end
end

inp = Day2.parse("inp.txt")
# IO.inspect(inp)
distmap = genmap.("roygbv")
# IO.inspect(distmap, pretty: true, binaries: :as_strings)
IO.puts("p1: #{Day2.dostuff(inp, 0, ?r, distmap)}")

part2 = fn input ->
    order = [?r, ?v, ?b, ?g, ?y, ?o] |> Enum.with_index() |> Map.new()
    {ans, _} = input
        |> String.to_charlist()
        |> Enum.frequencies()
        |> Enum.sort_by(&Map.get(order, elem(&1, 0)))
        |> Enum.reduce({0, ?r}, fn ({i, v}, {acc, curr}) ->
            {
                acc + distmap[curr][i] + 6 * (v - 1),
                i
            }
        end)
    ans
end
IO.puts("p2: #{part2.(inp)}")
