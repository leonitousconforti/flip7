// A file's key: its game's name, its instant's index in the game, and its own
// name. Each instant is kept as the files Persistence keeps it in on disk
type FileKey = [game: string, index: number, file: string];

// Earlier versions kept games in shapes of their own, so their games are
// dropped rather than read
const database = await new Promise<IDBDatabase>((resolve, reject) => {
    const request = indexedDB.open("flip7", 5);
    request.onsuccess = () => resolve(request.result);
    request.onerror = () => reject(request.error);
    request.onupgradeneeded = () => {
        const opened = request.result;
        for (const store of Array.from(opened.objectStoreNames)) {
            opened.deleteObjectStore(store);
        }
        opened.createObjectStore("files");
    };
});

// The keys that start with a prefix. A key sorts after its prefix, and arrays
// sort after numbers and strings, so the prefix followed by an empty array
// sorts after every key that starts with it
function startingWith(...prefix: (string | number)[]): IDBKeyRange {
    return IDBKeyRange.bound(prefix, [...prefix, []]);
}

// Runs act in one transaction, which commits every request act makes or none,
// and resolves to what act returns once it has committed
function transact<T>(
    mode: IDBTransactionMode,
    act: (files: IDBObjectStore) => T,
): Promise<T> {
    return new Promise((resolve, reject) => {
        const transaction = database.transaction("files", mode);
        const acted = act(transaction.objectStore("files"));
        transaction.oncomplete = () => resolve(acted);
        transaction.onerror = () => reject(transaction.error);
        transaction.onabort = () => reject(transaction.error);
    });
}

// The names of the games kept, in order, as a JSON array. Keys sort by game
// first, so the cursor visits a game's first key and skips past the rest of
// its keys to the next game's
export function games(): Promise<string> {
    return new Promise((resolve, reject) => {
        const names: string[] = [];
        const request = database
            .transaction("files")
            .objectStore("files")
            .openKeyCursor();

        request.onerror = () => reject(request.error);
        request.onsuccess = () => {
            const cursor = request.result;

            if (cursor !== null) {
                const [game] = cursor.key as FileKey;
                names.push(game);
                cursor.continue(startingWith(game).upper);
            } else {
                resolve(JSON.stringify(names));
            }
        };
    });
}

// Whether an instant is kept. Its files are kept in one transaction, so once
// any of them is, all of them are
export async function exists(game: string, index: number): Promise<boolean> {
    const count = await transact("readonly", (files) =>
        files.count(startingWith(game, index)),
    );
    return count.result > 0;
}

// An instant's files, as a JSON object of each file's name to its text
export async function read(game: string, index: number): Promise<string> {
    const instant = startingWith(game, index);
    const [keys, texts] = await transact(
        "readonly",
        (files) => [files.getAllKeys(instant), files.getAll(instant)] as const,
    );
    if (keys.result.length === 0) throw new Error(`${game} keeps no instant ${index}`);

    const named = keys.result.map((key, at) => {
        const [, , file] = key as FileKey;
        return [file, texts.result[at]];
    });
    return JSON.stringify(Object.fromEntries(named));
}

// Keeps an instant's files, given as a JSON object of each file's name to its
// text, in place of any it had
export async function keep(
    game: string,
    index: number,
    json: string,
): Promise<void> {
    const named: Record<string, string> = JSON.parse(json);
    await transact("readwrite", (files) => {
        files.delete(startingWith(game, index));
        for (const [file, text] of Object.entries(named)) {
            const key: FileKey = [game, index, file];
            files.put(text, key);
        }
    });
}

// Forgets a game: every file of every instant of it
export async function forget(game: string): Promise<void> {
    await transact("readwrite", (files) => files.delete(startingWith(game)));
}
