/// <summary>
/// What happens over a game, counted from its timeline instant by instant: how
/// many rounds it lasts and, for each player, by round, the turns they take,
/// the aims they make, the points they score, the flip7s they achieve and the
/// times they bust, the rounds they win, and whether they sit at the game and
/// win it. The stats of several games aggregate into their mean.
/// </summary>
module public Flip7.TimelineStats

/// <summary>
/// What a game's timeline adds up to so far, or what several games' add up to
/// on average.
/// </summary>
type public Stats = {
    /// How many rounds were played
    Rounds: float

    /// How many turns each player made by round
    Decisions: Map<uint, Map<string, float>>
    /// How many targeting decisions each player made by round
    Targeting: Map<uint, Map<string, float>>

    /// How many points each player scored by round
    Points: Map<uint, Map<string, float>>
    /// How many flip7s each player achieved by round
    Flip7s: Map<uint, Map<string, float>>
    /// How many times each player busted by round
    Busts: Map<uint, Map<string, float>>
    /// On what rounds did each player win
    Wins: Map<string, uint list>

    /// Who sat at the game, each at 1: over several games, the share of them
    /// each player sat at
    Seated: Map<string, float>
    /// Who won the game, once someone reaches 200 points: the one with the
    /// most points at 1, or those tied for the most at an even share of it.
    /// Over several games, the share of them each player won
    Won: Map<string, float>
}

/// <summary>
/// The stats of a game before its first instant, or of no games.
/// </summary>
let public Empty: Stats = {
    Rounds = 0.0
    Decisions = Map.empty
    Targeting = Map.empty
    Points = Map.empty
    Flip7s = Map.empty
    Busts = Map.empty
    Wins = Map.empty
    Seated = Map.empty
    Won = Map.empty
}

let private currentRound (stats: Stats) : uint = uint stats.Rounds + 1u
let private tally (byRound: Map<uint, Map<string, float>>) (round: uint) (player: string) =
    let players = byRound |> Map.tryFind round |> Option.defaultValue Map.empty
    let count = players |> Map.tryFind player |> Option.defaultValue 0.0
    byRound |> Map.add round (players |> Map.add player (count + 1.0))

let private updateRoundEnded (stats: Stats) (scoreboard: Map<string, uint>) : Stats =
    let round = currentRound stats
    let scoreboard' = scoreboard |> Map.map (fun _ score -> float score)
    let points = Map.add round scoreboard' stats.Points
    let maxScore = scoreboard |> Map.toList |> List.map snd |> List.max

    let wins =
        scoreboard
        |> Map.toList
        |> List.filter (fun (_player, score) -> score = maxScore)
        |> List.map fst
        |> List.fold
            (fun wins player ->
                let rounds = wins |> Map.tryFind player |> Option.defaultValue []
                wins |> Map.add player (round :: rounds)
            )
            stats.Wins

    {
        stats with
            Points = points
            Rounds = float round
            Wins = wins
    }

/// <summary>
/// The stats with the next instant of the game counted in.
/// </summary>
let public Update (stats: Stats) (instant: Instant) : Stats =
    let round = currentRound stats
    match instant.Event with
    | Event.TableSeated -> {
        stats with
            Seated = instant.Players |> List.map (fun player -> player.Name, 1.0) |> Map.ofList
      }
    | Event.RoundEnded scoreboard ->
        let stats = updateRoundEnded stats scoreboard
        let best =
            instant.Players |> List.fold (fun best player -> max best player.FirmScore) 0u

        if best >= 200u then
            let leaders = instant.Players |> List.filter (fun player -> player.FirmScore = best)

            {
                stats with
                    Won =
                        leaders
                        |> List.map (fun player -> player.Name, 1.0 / float leaders.Length)
                        |> Map.ofList
            }
        else
            stats
    | Event.Busted(player, _) -> { stats with Busts = tally stats.Busts round player }
    | Event.Flip7Achieved player -> { stats with Flip7s = tally stats.Flip7s round player }
    | Event.Drew(player, _)
    | Event.Stood player -> {
        stats with
            Decisions = tally stats.Decisions round player
      }
    | Event.Froze(player, _)
    | Event.SecondChancePassed(player, _)
    | Event.Dealt3(player, _, _, _) -> {
        stats with
            Targeting = tally stats.Targeting round player
      }
    | _ -> stats

/// <summary>
/// Stats paired with the games they cover, merged as a games-weighted mean. The
/// mean runs over every key on either side with an absent key counting as zero:
/// a player who made no targeting decision in a game, or a round that only a
/// long game reached, still averages in as nothing for that game.
/// </summary>
let public Aggregate ((games1, stats1): uint * Stats) ((games2, stats2): uint * Stats) : uint * Stats =
    if games1 + games2 = 0u then
        0u, Empty
    else

    let weight1, weight2 = float games1, float games2
    let mean (a: float) (b: float) : float =
        (a * weight1 + b * weight2) / (weight1 + weight2)

    let merge (zero: 'v) (combine: 'v -> 'v -> 'v) (a: Map<'k, 'v>) (b: Map<'k, 'v>) : Map<'k, 'v> =
        Seq.append (Map.keys a) (Map.keys b)
        |> Seq.distinct
        |> Seq.map (fun key ->
            let valueA = a |> Map.tryFind key |> Option.defaultValue zero
            let valueB = b |> Map.tryFind key |> Option.defaultValue zero
            key, combine valueA valueB
        )
        |> Map.ofSeq

    let meanByRound = merge Map.empty (merge 0.0 mean)

    games1 + games2,
    {
        Rounds = mean stats1.Rounds stats2.Rounds
        Decisions = meanByRound stats1.Decisions stats2.Decisions
        Targeting = meanByRound stats1.Targeting stats2.Targeting
        Points = meanByRound stats1.Points stats2.Points
        Flip7s = meanByRound stats1.Flip7s stats2.Flip7s
        Busts = meanByRound stats1.Busts stats2.Busts
        Wins = merge List.empty List.append stats1.Wins stats2.Wins
        Seated = merge 0.0 mean stats1.Seated stats2.Seated
        Won = merge 0.0 mean stats1.Won stats2.Won
    }

/// <summary>
/// A player's count over every round of a game, of one of the counts kept by
/// round, such as their points: over several games, per game.
/// </summary>
let public Total (byRound: Map<uint, Map<string, float>>) (player: string) : float =
    byRound
    |> Map.toSeq
    |> Seq.sumBy (fun (_, players) -> players |> Map.tryFind player |> Option.defaultValue 0.0)

/// <summary>
/// The share of the games a player sat at that they won, ties split, and its
/// standard error, from stats paired with the games they cover, or None before
/// they have sat at two. A share p of n games won spreads no more than a coin
/// landing that way as often does, so the error is taken as
/// sqrt(p (1 - p) / n), which it is when no game was tied.
/// </summary>
let public WinRate ((games, stats): uint * Stats) (player: string) : (float * float) option =
    let seated =
        round ((stats.Seated |> Map.tryFind player |> Option.defaultValue 0.0) * float games)

    if seated < 2.0 then
        None
    else
        let won = (stats.Won |> Map.tryFind player |> Option.defaultValue 0.0) * float games
        let rate = won / seated
        Some(rate, sqrt (rate * (1.0 - rate) / seated))

/// <summary>
/// Stats paired with the games they cover, written out a line for each count.
/// </summary>
let public Summary ((games, stats): uint * Stats) : string =
    let perPlayer (byRound: Map<uint, Map<string, float>>) : string =
        byRound
        |> Map.toList
        |> List.collect (fun (_round, players) -> Map.toList players)
        |> List.groupBy fst
        |> List.map (fun (player, rounds) -> player, rounds |> List.sumBy snd)
        |> List.sortBy fst
        |> List.map (fun (player, total) -> $"{player}: %.2f{total}")
        |> String.concat ", "

    let wins =
        stats.Wins
        |> Map.toList
        |> List.map (fun (player, rounds) -> $"{player}: {List.length rounds}")
        |> String.concat ", "

    $"Games: {games}, rounds per game: %.2f{stats.Rounds}\n"
    + $"Decisions per player per game: {perPlayer stats.Decisions}\n"
    + $"Targeting decisions per player per game: {perPlayer stats.Targeting}\n"
    + $"Points per player per game: {perPlayer stats.Points}\n"
    + $"Flip7s per player per game: {perPlayer stats.Flip7s}\n"
    + $"Wins per player per game: {wins}"
