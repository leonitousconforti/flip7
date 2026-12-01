/// Connections to apps on other devices over the browser's own WebRTC (see
/// peers.ts), which the terminal app's SIPSorcery connects to as well: the page
/// makes each connection and knows it by a number, and the messages over it are
/// pulled one at a time, as keys are
module public BrowserPeers

open System.Text.Json
open System.Threading.Tasks

// Starts a connection for an app on another device to join, as JSON: the
// connection's peer number and the sdp of its offer
let private offer: unit -> Task<string> = BrowserBindings.Bind "offer"

// Takes the answer to a connection offered here, completing once the
// connection opens
let private accept: int * string -> Task = BrowserBindings.Bind "accept"

// Joins the connection an app on another device offered, as JSON: the
// connection's peer number and the sdp of its answer
let private answer: string -> Task<string> = BrowserBindings.Bind "answer"

// Completes once a connection joined here opens
let private opened: int -> Task = BrowserBindings.Bind "opened"

// Sends a message over a connection
let private send: int * string -> unit = BrowserBindings.Bind "send"

// The next message over a connection, or null once it has closed
let private receive: int -> Task<string> = BrowserBindings.Bind "receive"

// Closes a connection
let private close: int -> unit = BrowserBindings.Bind "close"

// A connection the page made, known to it by a number
let private peer (number: int) : Mvu.Peer = {
    Send = fun message -> send (number, message)
    Receive = async {
        let! message = receive number |> Async.Await
        return Option.ofObj message
    }
    Close = fun () -> close number
}

// The connection's number and session description the page answers with
let private described (json: string) : int * string =
    use description = JsonDocument.Parse json
    description.RootElement.GetProperty("peer").GetInt32(), description.RootElement.GetProperty("sdp").GetString()

/// Starts a connection for an app on another device to join: the offer to
/// carry to it, and what connects once given its answer
let public Offer: Async<string * (string -> Async<Mvu.Peer>)> = async {
    let! offered = offer () |> Async.Await
    let number, offer = described offered

    let accept (answer: string) : Async<Mvu.Peer> = async {
        do! accept (number, answer) |> Async.Await
        return peer number
    }

    return offer, accept
}

/// Joins the connection an app on another device offered: the answer to carry
/// back to it, and the connection once that app takes the answer
let public Answer (offer: string) : Async<string * Async<Mvu.Peer>> = async {
    let! answered = answer offer |> Async.Await
    let number, answer = described answered

    let opened = async {
        do! opened number |> Async.Await
        return peer number
    }

    return answer, opened
}
