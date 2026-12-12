// Connections to apps on other devices over the browser's own WebRTC, which
// the terminal app's SIPSorcery connects to as well: a data channel, opened by
// the app that offers, carries each message as a string. Each connection is
// known to .NET by a number. .NET pulls the messages, as it pulls keys, since
// calling into .NET from here would hold the browser's thread (see
// terminal.ts)

// A public STUN server tells each app the address the internet sees it at, so
// that apps behind home routers can reach each other
const configuration: RTCConfiguration = {
    iceServers: [{ urls: "stun:stun.l.google.com:19302" }],
};

// How long to wait for the addresses to be gathered, after which those found
// so far are sent
const gatherMilliseconds = 5000;

// How long a connection may go without a word, once open, before it counts as
// closed, though it might yet come back
const silentMilliseconds = 20000;

interface Connection {
    connection: RTCPeerConnection;
    channel?: RTCDataChannel;
    // Resolves once the data channel opens, and rejects if the connection
    // fails first
    opened: Promise<void>;
    open: () => void;
    fail: (reason: Error) => void;
    // Messages not yet pulled
    inbox: string[];
    closed: boolean;
    waiting?: (message: string | null) => void;
}

const connections = new Map<number, Connection>();
let next = 0;

const deliver = (connection: Connection, message: string): void => {
    const waiting = connection.waiting;
    if (waiting) {
        connection.waiting = undefined;
        waiting(message);
    } else {
        connection.inbox.push(message);
    }
};

// Ends a connection's messages once, however many ways it closes: whoever
// waits on the next message is told there is none, as is everyone after
const ended = (connection: Connection): void => {
    if (connection.closed) return;
    connection.closed = true;
    const waiting = connection.waiting;
    connection.waiting = undefined;
    waiting?.(null);
};

const track = (rtc: RTCPeerConnection): number => {
    let open = () => {};
    let fail = (_: Error) => {};
    const opened = new Promise<void>((resolve, reject) => {
        open = resolve;
        fail = reject;
    });

    const connection: Connection = { connection: rtc, opened, open, fail, inbox: [], closed: false };
    const id = next++;
    connections.set(id, connection);

    // A person carries the codes between devices, so the app that answers
    // checks the addresses it was offered long before the app that offered
    // takes the answer and checks back, and the browser may call the
    // connection failed meanwhile. It is waited on all the same, since it
    // comes back once the answer is taken. Once open, a connection that fails,
    // closes or stays silent too long ends its messages
    let silence: ReturnType<typeof setTimeout> | undefined;
    rtc.addEventListener("connectionstatechange", () => {
        const open = connection.channel?.readyState === "open";
        clearTimeout(silence);
        if (rtc.connectionState === "closed" || (open && rtc.connectionState === "failed")) {
            connection.fail(new Error("the connection closed"));
            ended(connection);
        } else if (open && rtc.connectionState === "disconnected") {
            silence = setTimeout(() => close(id), silentMilliseconds);
        }
    });

    return id;
};

// Takes the data channel the messages come over, before any can arrive
const carry = (connection: Connection, channel: RTCDataChannel): void => {
    connection.channel = channel;
    channel.addEventListener("message", (event) => deliver(connection, String(event.data)));
    channel.addEventListener("close", () => ended(connection));
    channel.addEventListener("open", () => connection.open());
    if (channel.readyState === "open") connection.open();
};

// Waits for the addresses to be gathered, so the session description carries
// them all, since there is no channel to send any found later
const gathered = async (rtc: RTCPeerConnection): Promise<void> => {
    if (rtc.iceGatheringState === "complete") return;
    await Promise.race([
        new Promise<void>((resolve) =>
            rtc.addEventListener("icegatheringstatechange", () => {
                if (rtc.iceGatheringState === "complete") resolve();
            }),
        ),
        new Promise<void>((resolve) => setTimeout(resolve, gatherMilliseconds)),
    ]);
};

const connectionOf = (id: number): Connection => {
    const connection = connections.get(id);
    if (connection === undefined) throw new Error(`no connection ${id}`);
    return connection;
};

// Starts a connection for an app on another device to join, as JSON: its
// number and the offer to carry to that app
const offer = async (): Promise<string> => {
    const rtc = new RTCPeerConnection(configuration);
    const id = track(rtc);
    carry(connectionOf(id), rtc.createDataChannel("flip7"));
    await rtc.setLocalDescription(await rtc.createOffer());
    await gathered(rtc);
    return JSON.stringify({ peer: id, sdp: rtc.localDescription!.sdp });
};

// Takes the answer of the app that joined a connection offered here, and
// resolves once the connection opens
const accept = async (id: number, sdp: string): Promise<void> => {
    const connection = connectionOf(id);
    await connection.connection.setRemoteDescription({ type: "answer", sdp });
    await connection.opened;
};

// Joins the connection an app on another device offered, as JSON: its number
// and the answer to carry back to that app
const answer = async (sdp: string): Promise<string> => {
    const rtc = new RTCPeerConnection(configuration);
    const id = track(rtc);
    const connection = connectionOf(id);
    rtc.addEventListener("datachannel", (event) => carry(connection, event.channel));
    await rtc.setRemoteDescription({ type: "offer", sdp });
    await rtc.setLocalDescription(await rtc.createAnswer());
    await gathered(rtc);
    return JSON.stringify({ peer: id, sdp: rtc.localDescription!.sdp });
};

// Resolves once a connection joined here opens
const opened = (id: number): Promise<void> => {
    return connectionOf(id).opened;
};

// Sends a message, dropped once the connection has closed
const send = (id: number, message: string): void => {
    const channel = connectionOf(id).channel;
    if (channel?.readyState === "open") channel.send(message);
};

// The next message, or null once the connection has closed
const receive = (id: number): Promise<string | null> => {
    const connection = connectionOf(id);
    const message = connection.inbox.shift();
    if (message !== undefined) return Promise.resolve(message);
    if (connection.closed) return Promise.resolve(null);
    return new Promise((resolve) => (connection.waiting = resolve));
};

const close = (id: number): void => {
    const connection = connectionOf(id);
    connection.channel?.close();
    connection.connection.close();
    ended(connection);
};

export { offer, accept, answer, opened, send, receive, close };
