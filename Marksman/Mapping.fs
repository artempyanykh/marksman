module Marksman.Mapping

open Marksman.MMap

type Mapping<'Dom, 'Cod> when 'Dom: comparison and 'Cod: comparison = {
    mapping: Map<'Dom, 'Cod>
    inverse: MMap<'Cod, 'Dom>
} with

    member this.Add(x: 'Dom, y: 'Cod) : Mapping<'Dom, 'Cod> =
        let cod = this.mapping.TryFind(x)

        let inverse =
            match cod with
            | None -> this.inverse
            | Some cod -> this.inverse.RemoveValue(cod, x)

        { mapping = this.mapping.Add(x, y); inverse = inverse.Add(y, x) }

    member this.TryImage(x: 'Dom) : option<'Cod> = Map.tryFind x this.mapping

    member this.TryPreImage(y: 'Cod) : option<Set<'Dom>> = this.inverse.TryFind(y)


module Mapping =
    let empty = { mapping = Map.empty; inverse = MMap.empty }

    let add (x: 'Dom) (y: 'Cod) (m: Mapping<'Dom, 'Cod>) = m.Add(x, y)

    let tryImage x (m: Mapping<'Dom, 'Cod>) = m.TryImage(x)

    let tryPreImage y (m: Mapping<'Dom, 'Cod>) = m.TryPreImage(y)
