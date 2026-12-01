/// Connections to apps on other devices over WebRTC, as SIPSorcery makes them,
/// which a browser's own WebRTC connects to as well: a data channel, opened by
/// the app that offers, carries each message as a string
module public ConsolePeers

open System
open System.Text
open System.Threading.Channels
open System.Threading.Tasks

open SIPSorcery.Net

open Flip7

// How long a connection may go without a word, once open, before it counts as
// closed, though it might yet come back
let private silentSeconds = 20.0

// A person carries the codes between devices, which takes far longer than the
// 16 seconds SIPSorcery gives a connection to be made: the app that answers
// starts checking the addresses it was offered at once, and has to keep at it
// until the app that offered takes the answer and checks back. A connection
// that stops answering once open is noticed by silentSeconds instead
do RtpIceChannel.FAILED_TIMEOUT_PERIOD <- 600

// A public STUN server tells each app the address the internet sees it at, so
// that apps behind home routers can reach each other. Every interface's
// address is offered as well, rather than only the default route's, which can
// be a VPN's that apps on the same network cannot reach
let private configuration () : RTCConfiguration =
    RTCConfiguration(
        iceServers = Collections.Generic.List [ RTCIceServer(urls = "stun:stun.l.google.com:19302") ],
        X_ICEIncludeAllInterfaceAddresses = true
    )

// Waits for the addresses to be gathered, so the session description carries
// them all, since there is no channel to send any found later. A STUN server
// that never answers is given up on after a few seconds, leaving the addresses
// found by then
let private gathered (connection: RTCPeerConnection) : Async<unit> = async {
    let complete = TaskCompletionSource()

    connection.add_onicegatheringstatechange (fun state ->
        if state = RTCIceGatheringState.complete then
            complete.TrySetResult() |> ignore
    )

    if connection.iceGatheringState = RTCIceGatheringState.complete then
        complete.TrySetResult() |> ignore

    let! _ =
        Task.WhenAny(complete.Task, Task.Delay(TimeSpan.FromSeconds 5.0)) |> Async.Await
    return ()
}

// A connection whose messages are queued as they arrive until read, open from
// whenever its data channel is given to it. Messages arrive on SIPSorcery's
// threads, and the queue hands them to whoever awaits them
type private Connection(connection: RTCPeerConnection) =
    let inbox = Channel.CreateUnbounded<string>()
    let opened =
        TaskCompletionSource<Mvu.Peer>(TaskCreationOptions.RunContinuationsAsynchronously)
    let mutable channel: RTCDataChannel option = None

    let close () = inbox.Writer.TryComplete() |> ignore

    let peer: Mvu.Peer = {
        Send =
            fun message ->
                match channel with
                | Some channel when channel.readyState = RTCDataChannelState.``open`` -> channel.send message
                | _ -> ()
        Receive = async {
            let! more = inbox.Reader.WaitToReadAsync() |> Async.Await

            match more, inbox.Reader.TryRead() with
            | true, (true, message) -> return Some message
            | _ -> return None
        }
        Close =
            fun () ->
                close ()
                connection.close ()
    }

    // Bumped each time the connection goes silent, so that only the latest
    // silence can count it as closed
    let mutable silences = 0

    do
        // A connection that fails before it opens fails whoever awaits it, and
        // one that fails or closes after ends its messages, as does one that
        // stays silent too long
        connection.add_onconnectionstatechange (fun state ->
            match state with
            | RTCPeerConnectionState.failed
            | RTCPeerConnectionState.closed ->
                opened.TrySetException(InvalidOperationException "the connection could not be made")
                |> ignore

                close ()
            | RTCPeerConnectionState.disconnected ->
                silences <- silences + 1
                let silence = silences

                async {
                    do! Async.Sleep(TimeSpan.FromSeconds silentSeconds)

                    if
                        silence = silences
                        && connection.connectionState <> RTCPeerConnectionState.connected
                    then
                        close ()
                        connection.close ()
                }
                |> Async.Start
            | RTCPeerConnectionState.connected -> silences <- silences + 1
            | _ -> ()
        )

    /// Takes the data channel the messages come over, before any can arrive,
    /// and opens once it does
    member _.Carry(dataChannel: RTCDataChannel) : unit =
        channel <- Some dataChannel

        dataChannel.add_onmessage (fun _ protocol data ->
            match protocol with
            | DataChannelPayloadProtocols.WebRTC_String ->
                inbox.Writer.TryWrite(Encoding.UTF8.GetString data) |> ignore
            | DataChannelPayloadProtocols.WebRTC_String_Empty -> inbox.Writer.TryWrite "" |> ignore
            | _ -> ()
        )

        dataChannel.add_onclose (fun () -> close ())
        dataChannel.add_onopen (fun () -> opened.TrySetResult peer |> ignore)

        if dataChannel.IsOpened then
            opened.TrySetResult peer |> ignore

    /// The connection, once its data channel opens
    member _.Opened: Async<Mvu.Peer> = Async.Await opened.Task

/// Starts a connection for an app on another device to join: the offer to
/// carry to it, and what connects once given its answer
let public Offer: Async<string * (string -> Async<Mvu.Peer>)> = async {
    let connection = new RTCPeerConnection(configuration ())
    let opening = Connection connection
    let! channel = connection.createDataChannel ("flip7", null) |> Async.Await
    opening.Carry channel
    do! gathered connection
    let offer = connection.createOffer null
    do! connection.setLocalDescription offer |> Async.Await

    let accept (answer: string) : Async<Mvu.Peer> = async {
        match
            connection.setRemoteDescription (RTCSessionDescriptionInit(``type`` = RTCSdpType.answer, sdp = answer))
        with
        | SetDescriptionResultEnum.OK -> return! opening.Opened
        | result -> return invalidOp $"the answer could not be taken ({result})"
    }

    return offer.sdp, accept
}

/// Joins the connection an app on another device offered: the answer to carry
/// back to it, and the connection once that app takes the answer
let public Answer (offer: string) : Async<string * Async<Mvu.Peer>> = async {
    let connection = new RTCPeerConnection(configuration ())
    let opening = Connection connection
    connection.add_ondatachannel (fun channel -> opening.Carry channel)

    match connection.setRemoteDescription (RTCSessionDescriptionInit(``type`` = RTCSdpType.offer, sdp = offer)) with
    | SetDescriptionResultEnum.OK -> ()
    | result -> invalidOp $"the offer could not be taken ({result})"

    do! gathered connection
    let answer = connection.createAnswer null
    do! connection.setLocalDescription answer |> Async.Await
    return answer.sdp, opening.Opened
}
