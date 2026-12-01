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
    | ConsoleKey.Spacebar, Some item when multi.Picked.Contains item -> { multi with Picked = multi.Picked.Remove item }
    | ConsoleKey.Spacebar, Some item -> { multi with Picked = multi.Picked.Add item }
    | ConsoleKey.A, Some _ when items |> List.forall multi.Picked.Contains -> { multi with Picked = Set.empty }
    | ConsoleKey.A, Some _ -> { multi with Picked = Set.ofList items }
    | key, _ -> { multi with Select = Select.Key rows key multi.Select }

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
    Select = Select.Relist items multi.Select
    Picked = Set.intersect multi.Picked (Set.ofList items)
}

/// The items as a select shows them, each marked ● once picked and ○ until then
let public View (columns: int) (rows: int) (line: 'item -> string) (multi: Model<'item>) : string list =
    multi.Select
    |> Select.View columns rows (fun item -> (if multi.Picked.Contains item then "● " else "○ ") + line item)
