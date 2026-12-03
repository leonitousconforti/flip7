module public Select

/// Items listed with one of them chosen. The choice is kept by the item itself
/// rather than by where it sits, so that it stays on the same item as items
/// come and go around it
type public Model<'item when 'item: equality> = {
    Items: 'item list
    // The item chosen: None until a key moves the choice, which sits on the
    // first item until then
    Choice: 'item option
}

/// Items listed with the choice on the first
let public Make (items: 'item list) : Model<'item> = { Items = items; Choice = None }

/// Where the choice sits: on the item chosen while it is listed, otherwise on
/// the first
let public Index (select: Model<'item>) : int =
    select.Choice
    |> Option.bind (fun item -> List.tryFindIndex ((=) item) select.Items)
    |> Option.defaultValue 0

/// The item chosen, unless none are listed
let public Chosen (select: Model<'item>) : 'item option =
    List.tryItem (Index select) select.Items

/// Moves the choice for a key: the arrows by one, page up and down by a page
/// some rows tall, and home and end to either end. Any other key leaves it
let public Key (rows: int) (key: System.ConsoleKey) (select: Model<'item>) : Model<'item> =
    let index = Index select
    let last = select.Items.Length - 1

    let moved =
        match key with
        | System.ConsoleKey.UpArrow -> Some(index - 1)
        | System.ConsoleKey.DownArrow -> Some(index + 1)
        | System.ConsoleKey.PageUp -> Some(index - rows)
        | System.ConsoleKey.PageDown -> Some(index + rows)
        | System.ConsoleKey.Home -> Some 0
        | System.ConsoleKey.End -> Some last
        | _ -> None

    match moved with
    | Some index when last >= 0 ->
        let index' = max 0 (min last index)
        { select with Choice = Some(List.item index' select.Items) }
    | _ -> select

/// Items listed afresh: the choice stays on its item while it is still listed,
/// and otherwise moves to the next item after it that is, or else to the last
let public Relist (items: 'item list) (select: Model<'item>) : Model<'item> = {
    Items = items
    Choice =
        select.Choice
        |> Option.bind (fun _ ->
            select.Items
            |> List.skip (Index select)
            |> List.tryFind (fun item -> List.contains item items)
            |> Option.orElse (List.tryLast items)
        )
}

/// Lines of a list in a window some rows tall, scrolled to keep the line chosen
/// in the middle, which is marked and highlighted across some columns. Each
/// line is plain text, cut to fit
let public Lines (columns: int) (rows: int) (choice: int) (lines: string list) : string list =
    let top = max 0 (min (choice - rows / 2) (List.length lines - rows))

    lines
    |> List.skip top
    |> List.truncate rows
    |> List.mapi (fun row line ->
        let line = fit (columns - 3) line

        if top + row = choice then
            styled [ Ansi.Inverse ] (padRight columns $" ▸ {line}")
        else
            $"   {line}"
    )

/// The items as lines of a list in a window some rows tall and some columns
/// wide, scrolled to keep the choice in the middle
let public View (columns: int) (rows: int) (line: 'item -> string) (select: Model<'item>) : string list =
    select.Items |> List.map line |> Lines columns rows (Index select)
