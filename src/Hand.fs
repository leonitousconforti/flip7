namespace Flip7

/// <summary>
/// A hand in flip7 is merely a list of cards.
/// </summary>
type public Hand = Card list

module public Hand =
    /// <summary>
    /// The number of distinct value cards in a hand; modifier and action cards
    /// do not count.
    /// </summary>
    let public UniqueValueCards: Hand -> int =
        List.filter (fun card -> card.IsValueCard) >> List.distinct >> List.length

    /// <summary>
    /// You are awarded the flip7 bonus if you have 7 or more distinct value
    /// cards in your hand.
    /// </summary>
    let public HasFlip7Bonus: Hand -> bool = UniqueValueCards >> (<=) 7

    /// <summary>
    /// The score of a hand can be calculated using the ScoreBuckets of each
    /// card in the hand. Since addition and subtraction are defined for
    /// ScoreBuckets, it is a simple sum.
    /// </summary>
    let public Score (hand: Hand) : uint =
        let maybeBonusPoints = {
            ScoreBuckets.Zero with
                BonusPoints = if HasFlip7Bonus hand then 15u else 0u
        }

        hand
        |> List.map (fun card -> card.Value)
        |> List.fold (+) ScoreBuckets.Zero
        |> (+) maybeBonusPoints
        |> ScoreBuckets.Total

    // How many value cards in a hand repeat one before them, and how many
    // SecondChance cards it holds to cancel them
    let private Duplicates (hand: Hand) : int * int =
        let _, dups, scs =
            hand
            |> List.fold
                (fun (seen, dups, scs) card ->
                    match card with
                    | ActionCard Card.SecondChance -> seen, dups, scs + 1
                    | ValueCard value when Set.contains value seen -> seen, dups + 1, scs
                    | ValueCard value -> Set.add value seen, dups, scs
                    | _ -> seen, dups, scs
                )
                (Set.empty, 0, 0)

        dups, scs

    /// <summary>
    /// A hand is a bust if it contains duplicate value cards that are not
    /// canceled out by SecondChance cards. The Reduce function can be used to
    /// determine if a hand is a bust and to produce a reduced hand with the
    /// duplicates and SecondChance cards removed.
    /// </summary>
    let public IsBust (hand: Hand) : bool =
        let dups, scs = Duplicates hand
        dups > scs

    /// <summary>
    /// The Reduce function takes a hand and produces a reduced hand with
    /// duplicate value cards and SecondChance cards removed. It also returns a
    /// boolean indicating whether the reduction still results in a bust (i.e.,
    /// there were more duplicate value cards than SecondChance cards), and the
    /// cards it removed.
    /// </summary>
    let public Reduce (hand: Hand) : bool * Hand * Hand =
        let dups, scs = Duplicates hand
        let cancelled = min dups scs

        // Walked from the oldest card, at the back, so the copy of a value that
        // stays is the one drawn first, dropping as many SecondChance cards and
        // later copies as cancel out
        let _, _, _, reduced, removed =
            (Set.empty, cancelled, cancelled, [], [])
            |> List.foldBack
                (fun card (seen, dupsToDrop, scsToDrop, kept, removed) ->
                    match card with
                    | ActionCard Card.SecondChance when scsToDrop > 0 ->
                        seen, dupsToDrop, scsToDrop - 1, kept, card :: removed
                    | ValueCard value when Set.contains value seen && dupsToDrop > 0 ->
                        seen, dupsToDrop - 1, scsToDrop, kept, card :: removed
                    | ValueCard value -> Set.add value seen, dupsToDrop, scsToDrop, card :: kept, removed
                    | _ -> seen, dupsToDrop, scsToDrop, card :: kept, removed
                )
                hand

        dups > scs, reduced, removed

    /// <summary>
    /// Parses a hand from a sequence of lines, where each line represents a
    /// card.
    /// </summary>
    let public Deserialize: (string seq) -> Hand = Seq.map Card.Parse >> Seq.toList

    /// <summary>
    /// Tries to parse a hand from a sequence of lines, where each line
    /// represents a card.
    /// </summary>
    let public TryDeserialize (lines: string seq) : Hand option =
        try
            Some(Deserialize lines)
        with :? System.FormatException ->
            None

    /// <summary>
    /// Converts a hand to an array of lines, where each line represents a card.
    /// </summary>
    let public Serialize: (Hand) -> string array =
        List.toArray >> Array.map (fun card -> $"{card}")
