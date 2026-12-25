module Marksman.Graph

open Marksman.MMap
open Marksman.Misc

/// Undirected graph
type Graph<'V> when 'V: comparison = { edges: MMap<'V, 'V> }

type GraphDifference<'V> when 'V: comparison = {
    edgeDifference: Difference<'V * 'V>
} with

    member this.IsEmpty() = Difference.isEmpty this.edgeDifference

    member this.CompactFormat() =
        let lines =
            seq {
                if not (Difference.isEmpty this.edgeDifference) then
                    yield "Edge difference:"
                    yield Indented(4, this.edgeDifference.CompactFormat()).ToString()
            }

        concatLines lines

module Graph =
    let empty = { edges = MMap.empty }

    let addEdge src dest g =
        let edges = g.edges |> MMap.add src dest |> MMap.add dest src
        { g with edges = edges }


    let difference g1 g2 =
        let edges1 = g1.edges |> MMap.toSeq |> Set.ofSeq
        let edges2 = g2.edges |> MMap.toSeq |> Set.ofSeq

        { edgeDifference = Difference.mk edges1 edges2 }
