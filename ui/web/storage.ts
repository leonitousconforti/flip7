// A file's key: its game's name, its instant's index in the game, and its own
// name, as Persistence.File names it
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

function transact<T>(
    mode: IDBTransactionMode,
    act: (files: IDBObjectStore) => IDBRequest<T>,
): Promise<T> {
    return new Promise((resolve, reject) => {
        const transaction = database.transaction("files", mode);
        const request = act(transaction.objectStore("files"));
        transaction.oncomplete = () => resolve(request.result);
        transaction.onerror = () => reject(transaction.error);
        transaction.onabort = () => reject(transaction.error);
    });
}

// The names of the games kept, in order, as a JSON array. Keys sort by game,
// then index, then file, so the cursor visits a game's first key and skips to
// the next game's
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
                cursor.continue([game, Infinity]);
            } else {
                resolve(JSON.stringify(names));
            }
        };
    });
}

// A file of an instant, or null when it is not kept
export async function read(
    game: string,
    index: number,
    file: string,
): Promise<string | null> {
    const key: FileKey = [game, index, file];
    const text = await transact("readonly", (files) => files.get(key));
    return text ?? null;
}

// Keeps a file of an instant, in place of what it held
export async function write(
    game: string,
    index: number,
    file: string,
    text: string,
): Promise<void> {
    const key: FileKey = [game, index, file];
    await transact("readwrite", (files) => files.put(text, key));
}

// Every key of a game sorts between its game's name with the lowest index and
// with the highest
export async function forget(game: string): Promise<void> {
    const keys = IDBKeyRange.bound([game, -Infinity], [game, Infinity]);
    await transact("readwrite", (files) => files.delete(keys));
}
