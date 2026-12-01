module public MultiSelect

open System

/// Items listed to pick any of, with one of them chosen to pick or leave
type public Model<'item when 'item: comparison> = { Select: Select.Model<'item>; Picked: Set<'item> }

/// Items listed with none picked and the choice on the first
let public Make (items: 'item list) : Model<'item> = { Select = Select.Make items; Picked = Set.empty }

/// Picks for a key: space picks the item chosen or leaves it, and a picks every
/// item or, once they all are, none. Any other key moves the choice as it moves
/// in a select
let public Key (rows: int) (key: ConsoleKey) (multi: Model<'item>) : Model<'item> =
    let items = multi.Select.Items

    match key, Select.Chosen multi.Select with
    | (ConsoleKey.Spacebar, Some item) when Set.contains item multi.Picked -> {
        multi with
            Picked = Set.remove item multi.Picked
      }
    | (ConsoleKey.Spacebar, Some item) when Set.contains item multi.Picked |> not -> {
        multi with
            Picked = Set.add item multi.Picked
      }
    | (ConsoleKey.A, Some _item) when Set.count multi.Picked = List.length items -> { multi with Picked = Set.empty }
    | (ConsoleKey.A, Some _item) when Set.count multi.Picked = 0 -> { multi with Picked = Set.ofList items }
    | (key, _item) -> { multi with Select = Select.Key rows key multi.Select }

/// The items picked, in the order listed, or the item chosen alone while none
/// are
let public Picks (multi: Model<'item>) : 'item list =
    if multi.Picked.IsEmpty then
        Select.Chosen multi.Select |> Option.toList
    else
        multi.Select.Items |> List.filter multi.Picked.Contains

/// Items listed afresh: the choice moves as it moves in a select, and only the
/// items still listed stay picked
let public Relist (items: 'item list) (multi: Model<'item>) : Model<'item> = {
    Picked = items |> Set.ofList |> Set.intersect multi.Picked
    Select = Select.Relist items multi.Select
}

/// The items as a select shows them, each marked ● once picked and ○ until then
let public View (columns: int) (rows: int) (line: 'item -> string) (multi: Model<'item>) : string list =
    let line' =
        fun item -> (if multi.Picked.Contains item then "● " else "○ ") + line item

    multi.Select |> Select.View columns rows line'
