// An 80 by 24 terminal on a canvas. It draws frames of ANSI styled text and
// reports key presses the way .NET's Console.ReadKey does in a macOS or Linux
// terminal, leaving Ctrl, Cmd and Alt shortcuts and Tab to the browser.

const columns = 80;
const rows = 24;

const palette = [
  "#000000",
  "#cd3131",
  "#00bc00",
  "#949800",
  "#0451a5",
  "#bc05bc",
  "#0598bc",
  "#555555",
  "#666666",
  "#cd3131",
  "#14ce14",
  "#b5ba00",
  "#0451a5",
  "#bc05bc",
  "#0598bc",
  "#a5a5a5",
];

const foreground = "#241623";
const background = "#f8f8f8";
const font = "15px ui-monospace, 'Cascadia Code', 'Source Code Pro', Menlo, Consolas, monospace";

// How a cell is drawn, as ANSI codes set it. The colors index the palette, and
// -1 is the terminal's own
interface Style {
  readonly fg: number;
  readonly bg: number;
  readonly bright: boolean;
  readonly dim: boolean;
  readonly italic: boolean;
  readonly underline: boolean;
  readonly inverse: boolean;
}

// A grapheme and its style. A wide one takes the next cell too, which holds
// no text
interface Cell {
  readonly text: string;
  readonly style: Style;
  readonly wide: boolean;
}

const plain: Style = { fg: -1, bg: -1, bright: false, dim: false, italic: false, underline: false, inverse: false };
const blank: Cell = { text: " ", style: plain, wide: false };

function apply(style: Style, code: number): Style {
  if (code === 0) return plain;
  if (code === 1) return { ...style, bright: true };
  if (code === 2) return { ...style, dim: true };
  if (code === 3) return { ...style, italic: true };
  if (code === 4) return { ...style, underline: true };
  if (code === 7) return { ...style, inverse: true };
  if (code >= 30 && code <= 37) return { ...style, fg: code - 30 };
  if (code >= 90 && code <= 97) return { ...style, fg: code - 82 };
  if (code >= 40 && code <= 47) return { ...style, bg: code - 40 };
  return style;
}

const segmenter = new Intl.Segmenter();
const pictographic = /\p{Extended_Pictographic}/u;

// Each row of cells holds a grapheme and its style. An emoji takes two
// columns, and the second is left empty
function parse(frame: string): Cell[][] {
  const grid = Array.from({ length: rows }, () => Array<Cell>(columns).fill(blank));

  frame
    .split("\n")
    .slice(0, rows)
    .forEach((line, row) => {
      let style = plain;
      let column = 0;

      for (const part of line.split(/(\x1b\[[0-9;]*m)/)) {
        if (part.startsWith("\x1b[")) {
          for (const code of part.slice(2, -1).split(";")) {
            style = apply(style, code === "" ? 0 : Number(code));
          }
          continue;
        }

        for (const { segment } of segmenter.segment(part)) {
          const wide = pictographic.test(segment);
          const width = wide ? 2 : 1;

          if (column + width <= columns) {
            grid[row][column] = { text: segment, style, wide };
            if (wide) grid[row][column + 1] = { text: "", style, wide: false };
          }

          column += width;
        }
      }
    });

  return grid;
}

// Box drawing is drawn as one pixel lines, up, down, left and right of the
// middle of a cell, so the lines meet across cells as a font's glyphs need not
type Join = readonly [up: boolean, down: boolean, left: boolean, right: boolean];

const joins: { readonly [box: string]: Join | undefined } = {
  "─": [false, false, true, true],
  "│": [true, true, false, false],
  "┌": [false, true, false, true],
  "┐": [false, true, true, false],
  "└": [true, false, false, true],
  "┘": [true, false, true, false],
  "├": [true, true, false, true],
  "┤": [true, true, true, false],
};

// A key press as .NET reports one: its ConsoleKey, key character and
// ConsoleModifiers
interface Key {
  key: number;
  char: number;
  modifiers: number;
}

const shift = 2;

const named: { readonly [name: string]: readonly [key: number, char: number] | undefined } = {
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
  if (event.key >= "a" && event.key <= "z") return { key: char - 32, char, modifiers: 0 };
  if (event.key >= "A" && event.key <= "Z") return { key: char, char, modifiers: shift };
  if (event.key >= "0" && event.key <= "9") return { key: char, char, modifiers: 0 };
  return { key: symbols[event.key] ?? 0, char, modifiers: 0 };
}

export function createTerminal(canvas: HTMLCanvasElement) {
  // Null only for a canvas that already has another kind of context
  const context = canvas.getContext("2d")!;
  context.font = font;
  const cellWidth = Math.ceil(context.measureText("M").width);
  const cellHeight = 20;
  const width = cellWidth * columns;
  const height = cellHeight * rows;
  const ratio = window.devicePixelRatio;
  canvas.width = width * ratio;
  canvas.height = height * ratio;
  // As wide as the page allows, and no taller than the window
  canvas.style.width = `min(100%, ${((100 * width) / height).toFixed(3)}vh)`;
  canvas.style.aspectRatio = `${width} / ${height}`;
  canvas.addEventListener("pointerdown", () => canvas.focus());

  function show(frame: string): void {
    const grid = parse(frame);
    context.setTransform(ratio, 0, 0, ratio, 0, 0);
    context.globalAlpha = 1;
    context.fillStyle = background;
    context.fillRect(0, 0, width, height);
    context.textBaseline = "middle";

    for (let row = 0; row < rows; row++) {
      for (let column = 0; column < columns; column++) {
        const cell = grid[row][column];
        if (cell.text === "") continue;

        const style = cell.style;
        let fg = style.fg < 0 ? foreground : palette[style.fg];
        let bg = style.bg < 0 ? background : palette[style.bg];
        if (style.inverse) [fg, bg] = [bg, fg];

        const x = column * cellWidth;
        const y = row * cellHeight;
        const span = cell.wide ? 2 * cellWidth : cellWidth;

        if (bg !== background) {
          context.globalAlpha = 1;
          context.fillStyle = bg;
          context.fillRect(x, y, span, cellHeight);
        }

        if (cell.text === " " && !style.underline) continue;

        context.globalAlpha = style.dim ? 0.5 : 1;
        context.fillStyle = fg;
        const join = joins[cell.text];

        if (join) {
          const [up, down, left, right] = join;
          const middleX = x + Math.floor(span / 2);
          const middleY = y + Math.floor(cellHeight / 2);
          const fromX = left ? x : middleX;
          const toX = right ? x + span : middleX + 1;
          context.fillRect(fromX, middleY, toX - fromX, 1);
          if (up) context.fillRect(middleX, y, 1, middleY - y);
          if (down) context.fillRect(middleX, middleY + 1, 1, y + cellHeight - middleY - 1);
        } else {
          context.font = (style.italic ? "italic " : "") + (style.bright ? "bold " : "") + font;
          const textWidth = context.measureText(cell.text).width;
          context.fillText(cell.text, x + (span - textWidth) / 2, y + cellHeight / 2);
        }

        if (style.underline) context.fillRect(x, y + cellHeight - 3, span, 1);
      }
    }
  }

  // Key presses queue here until .NET asks for the next one. Calling into .NET
  // instead would hold the browser's thread until .NET took the key, and .NET
  // refuses to draw a frame while that thread is held
  const pressed: string[] = [];
  let waiting: ((key: string) => void) | undefined;

  canvas.addEventListener("keydown", (event) => {
    const altGraph = event.getModifierState("AltGraph");
    const shortcut = event.metaKey || ((event.ctrlKey || event.altKey) && !altGraph);
    if (shortcut) return;

    const key = keyOf(event);
    if (key === undefined) return;

    event.preventDefault();
    if (waiting) {
      waiting(JSON.stringify(key));
      waiting = undefined;
    } else {
      pressed.push(JSON.stringify(key));
    }
  });

  // The next key press, as a Key in JSON
  function nextKey(): Promise<string> {
    const key = pressed.shift();
    if (key !== undefined) return Promise.resolve(key);
    return new Promise((resolve) => (waiting = resolve));
  }

  return { show, nextKey };
}
