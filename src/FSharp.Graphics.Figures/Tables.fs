namespace FSharp.Graphics.Figures

open System
open FSharp.Graphics.Plot
open FSharp.Wasm.Frame

/// Figures from a `Table` of the data layer: columns by name in, what a figure reads out.  Grouping, sums and order are the table's own (`Table.groupBy`), graphs come from
/// `Network.ofTable` and hierarchies from `Table.hierarchy`: nothing of that is done a second time here.
module Tables =

    let private column (name: string) (t: Table) : Result<Column, string> =
        match Table.column name t with
        | Some c -> Ok c
        | None -> Error("no column " + name)

    let private texts (c: Column) : string[] = Array.init (Column.length c) (Column.text c)

    let private numbers (name: string) (t: Table) : Result<float[], string> =
        column name t
        |> Result.bind (fun c ->
            match c with
            | Floats a -> Ok a
            | Ints a -> Ok(Array.map float a)
            | _ -> Error("column " + name + " is " + Column.kind c + ", not a number"))

    /// The sum of `value` for every `row` and `column`, both in the order they first appear; NaN where there is no row.
    let pivot (row: string) (col: string) (value: string) (t: Table) : Result<string[] * string[] * float[][], string> =
        Table.groupBy [ row; col ] [ "~value", Reduce.Sum value ] t
        |> Result.bind (fun g ->
            column row g
            |> Result.bind (fun r ->
                column col g
                |> Result.bind (fun c ->
                    numbers "~value" g
                    |> Result.map (fun v ->
                        let rowOf = texts r
                        let colOf = texts c
                        let rows = Array.distinct rowOf
                        let cols = Array.distinct colOf
                        let cells = Array.init rows.Length (fun _ -> Array.create cols.Length nan)
                        for i in 0 .. g.Count - 1 do
                            cells.[Array.IndexOf(rows, rowOf.[i])].[Array.IndexOf(cols, colOf.[i])] <- v.[i]
                        rows, cols, cells))))

    /// A spec of `kind`: a series for every value of the column `series`, over the values of the column `category`, summing `value`.
    let series (kind: ChartKind) (category: string) (series: string) (value: string) (t: Table) : Result<Spec, string> =
        pivot series category value t
        |> Result.map (fun (names, categories, cells) ->
            { Spec.empty with
                Categories = categories
                Series = names |> Array.mapi (fun i n -> Series.make kind n cells.[i]) })

    /// A spec of `kind`: a series for every column of `values`, summed for every value of the column `category`.
    let columns (kind: ChartKind) (category: string) (values: string list) (t: Table) : Result<Spec, string> =
        Table.groupBy [ category ] (values |> List.map (fun v -> v, Reduce.Sum v)) t
        |> Result.bind (fun g ->
            column category g
            |> Result.map (fun c ->
                { Spec.empty with
                    Categories = texts c
                    Series =
                        values
                        |> Array.ofList
                        |> Array.map (fun v -> Series.make kind v (match numbers v g with | Ok a -> a | Error _ -> [||])) }))

    /// The values of `value` for every value of `group`: what boxes, violins and swarms are made of.
    let samples (group: string) (value: string) (t: Table) : Result<string[] * float[][], string> =
        column group t
        |> Result.bind (fun g ->
            numbers value t
            |> Result.map (fun v ->
                let of' = texts g
                let groups = Array.distinct of'
                let found = groups |> Array.map (fun _ -> ResizeArray<float>())
                for i in 0 .. t.Count - 1 do
                    found.[Array.IndexOf(groups, of'.[i])].Add v.[i]
                groups, found |> Array.map (fun r -> r.ToArray())))

    /// The sum of `value` for every `key`, as names and numbers: what colours the regions of a map.
    let values (key: string) (value: string) (t: Table) : Result<(string * float)[], string> =
        Table.groupBy [ key ] [ "~value", Reduce.Sum value ] t
        |> Result.bind (fun g ->
            column key g
            |> Result.bind (fun k -> numbers "~value" g |> Result.map (fun v -> Array.zip (texts k) v)))

    /// Small multiples: a figure for every value of the column `by`, each made of the rows that have it, side by side.
    let facet (title: string) (perRow: int) (by: string) (figure: string -> Table -> Figure) (t: Table) : Result<Figure, string> =
        column by t
        |> Result.map (fun c ->
            let of' = texts c
            Array.distinct of'
            |> Array.map (fun name -> figure name (Table.filter (fun i -> of'.[i] = name) t))
            |> List.ofArray
            |> Figure.grid title perRow)
