defmodule Day1 do
    def p([], m) do
        m
    end

    def p([x | tail], m) do
        case m do
            %{^x => v} -> p(tail, %{m | x => v + 1})
            _ -> p(tail, Map.put(m, x, 1))
        end
    end

end

mul3 = fn ([{a, _}, {b, _}, {c, _} | _tail]) ->
    a * b * c
end

with {:ok, content} <- File.read("inp.txt") do
    content
    |> String.split("\n", trim: true)
    # |> inspect() |> IO.puts()
    |> Enum.map(&String.to_integer(&1))
    # |> IO.inspect(charlists: :as_lists)
    |> Day1.p(%{})
    # |> Enum.sort_by(&elem(&1, 1), :desc) # p1
    |> Enum.sort_by(&elem(&1, 1), :asc) # p2
    |> Enum.take(3)
    |> mul3.()
    |> IO.puts()
end

