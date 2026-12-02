// An 80 by 24 terminal on the page, drawn by xterm.js. It shows frames of ANSI
// styled text and reports key presses the way .NET's Console.ReadKey does in a
// macOS or Linux terminal, leaving Ctrl, Cmd and Alt shortcuts and Tab to the
// browser.

import { UnicodeGraphemesAddon } from "@xterm/addon-unicode-graphemes";
import { WebglAddon } from "@xterm/addon-webgl";
import { Terminal } from "@xterm/xterm";

const cols = 80;
const rows = 24;

// The light colors the frames are drawn in
const theme = {
    foreground: "#241623",
    background: "#f8f8f8",
    black: "#000000",
    red: "#cd3131",
    green: "#00bc00",
    yellow: "#949800",
    blue: "#0451a5",
    magenta: "#bc05bc",
    cyan: "#0598bc",
    white: "#555555",
    brightBlack: "#666666",
    brightRed: "#cd3131",
    brightGreen: "#14ce14",
    brightYellow: "#b5ba00",
    brightBlue: "#0451a5",
    brightMagenta: "#bc05bc",
    brightCyan: "#0598bc",
    brightWhite: "#a5a5a5",
};

const fontSize = 15;
const lineHeight = 1.2;
const fontFamily =
    "ui-monospace, 'Cascadia Code', 'Source Code Pro', Menlo, Consolas, monospace";

// A key press as .NET reports one: its ConsoleKey, key character and
// ConsoleModifiers
interface Key {
    key: number;
    char: number;
    modifiers: number;
}

const shift = 2;

const named: {
    readonly [name: string]: readonly [key: number, char: number] | undefined;
} = {
    ArrowLeft: [37, 0],
    ArrowRight: [39, 0],
    ArrowUp: [38, 0],
    ArrowDown: [40, 0],
    Home: [36, 0],
    End: [35, 0],
    PageUp: [33, 0],
    PageDown: [34, 0],
    Enter: [13, 13],
    Escape: [27, 27],
    Backspace: [8, 8],
};

const symbols: { readonly [symbol: string]: number | undefined } = {
    " ": 32,
    "+": 107,
    "-": 109,
    "*": 106,
    "/": 111,
    ",": 188,
    ".": 190,
};

function keyOf(event: KeyboardEvent): Key | undefined {
    const name = named[event.key];
    if (name !== undefined) {
        const [key, char] = name;
        return { key, char, modifiers: event.shiftKey ? shift : 0 };
    }

    if (event.key.length !== 1) return undefined;

    const char = event.key.charCodeAt(0);
    if (event.key >= "a" && event.key <= "z")
        return { key: char - 32, char, modifiers: 0 };
    if (event.key >= "A" && event.key <= "Z")
        return { key: char, char, modifiers: shift };
    if (event.key >= "0" && event.key <= "9")
        return { key: char, char, modifiers: 0 };
    else return { key: symbols[event.key] ?? 0, char, modifiers: 0 };
}

export function createTerminal(element: HTMLElement) {
    const terminal = new Terminal({
        cols,
        rows,
        theme,
        fontFamily,
        fontSize,
        lineHeight,
        // Bold text keeps its color rather than taking the bright one
        drawBoldTextInBrightColors: false,
        scrollback: 0,
        disableStdin: true,
        // Choosing Unicode rules, below, is a proposed API
        allowProposedApi: true,
    });

    // Emoji take two columns, as the frames are laid out for
    terminal.loadAddon(new UnicodeGraphemesAddon());
    terminal.unicode.activeVersion = "15-graphemes";
    terminal.open(element);

    // Box drawing is drawn as lines rather than taken from the font, so the
    // lines meet across cells
    terminal.loadAddon(new WebglAddon());
    terminal.attachCustomKeyEventHandler(() => false);

    // No cursor, and no wrapping, so an overlong line cannot scroll the frame
    terminal.write("\x1b[?25l\x1b[?7l");
    terminal.focus();

    // As wide as the page allows, up to 1100 pixels, and no taller than the
    // window: the font grows or shrinks by how far the screen is from that
    const screen = element.querySelector<HTMLElement>(".xterm-screen")!;
    function fit(): void {
        const width = Math.min(
            window.innerWidth,
            1100,
            (window.innerHeight * screen.offsetWidth) / screen.offsetHeight,
        );
        terminal.options.fontSize =
            Math.floor(
                (terminal.options.fontSize! * width * 4) / screen.offsetWidth,
            ) / 4;
    }

    window.addEventListener("resize", fit);
    fit();

    // Each row of a frame replaces a row of the screen, starting unstyled as
    // every line of a frame does
    function show(frame: string): void {
        const lines = frame.split("\n");
        let text = "";
        for (let row = 0; row < rows; row++) {
            text += `\x1b[${row + 1};1H\x1b[0m\x1b[2K${lines[row] ?? ""}`;
        }
        terminal.write(text);
    }

    // Key presses queue here until .NET asks for the next one. Calling into
    // .NET instead would hold the browser's thread until .NET took the key, and
    // .NET refuses to draw a frame while that thread is held
    const pressed: string[] = [];
    let waiting: ((key: string) => void) | undefined;

    // Taken before xterm.js sees them, though it ignores keys anyway
    element.addEventListener(
        "keydown",
        (event) => {
            const altGraph = event.getModifierState("AltGraph");
            const shortcut =
                event.metaKey || ((event.ctrlKey || event.altKey) && !altGraph);
            if (shortcut) return;

            const key = keyOf(event);
            if (key === undefined) return;

            event.preventDefault();
            event.stopPropagation();
            if (waiting) {
                waiting(JSON.stringify(key));
                waiting = undefined;
            } else {
                pressed.push(JSON.stringify(key));
            }
        },
        { capture: true },
    );

    // The next key press, as a Key in JSON
    function nextKey(): Promise<string> {
        const key = pressed.shift();
        if (key !== undefined) return Promise.resolve(key);
        return new Promise((resolve) => (waiting = resolve));
    }

    return { show, nextKey };
}
