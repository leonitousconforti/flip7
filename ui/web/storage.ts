// A file's key: its game's name, its instant's index in the game, and its own
// name, as Persistence.InstantFile names it
type FileKey = [game: string, index: number, file: string];

// Earlier versions kept games in shapes of their own, so their games are
// dropped rather than read
const database = await new Promise<IDBDatabase>((resolve, reject) => {
    const request = indexedDB.open("flip7", 6);
    request.onsuccess = () => resolve(request.result);
    request.onerror = () => reject(request.error);
    request.onupgradeneeded = () => {
        const opened = request.result;
        for (const store of Array.from(opened.objectStoreNames)) {
            opened.deleteObjectStore(store);
        }
        opened.createObjectStore("instants");
    };
});

// Every key of a game sorts between its game's name with the lowest index and
// with the highest
const keysOf = (game: string): IDBKeyRange =>
    IDBKeyRange.bound([game, -Infinity], [game, Infinity]);

const transact = <T>(
    mode: IDBTransactionMode,
    act: (instants: IDBObjectStore) => IDBRequest<T>,
): Promise<T> => {
    return new Promise((resolve, reject) => {
        const transaction = database.transaction("instants", mode);
        const request = act(transaction.objectStore("instants"));
        transaction.oncomplete = () => resolve(request.result);
        transaction.onerror = () => reject(transaction.error);
        transaction.onabort = () => reject(transaction.error);
    });
};

// The names of the games kept, in order, as a JSON array. Keys sort by game,
// then index, then file, so the cursor visits a game's first key and skips to
// the next game's
const games = (): Promise<string> => {
    return new Promise((resolve, reject) => {
        const names: string[] = [];
        const request = database
            .transaction("instants")
            .objectStore("instants")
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
};

// A file of an instant, or null when it is not kept. A game that is not kept at
// all is an error, as it is on disk
const read = async (
    game: string,
    index: number,
    file: string,
): Promise<string | null> => {
    const key: FileKey = [game, index, file];
    const text = await transact("readonly", (instants) => instants.get(key));

    if (text !== undefined) {
        return text;
    }

    const kept = await transact("readonly", (instants) =>
        instants.getKey(keysOf(game)),
    );

    if (kept === undefined) {
        throw new Error(`No game named ${game} is kept`);
    }

    return null;
};

// Keeps a file of an instant, in place of what it held
const write = async (
    game: string,
    index: number,
    file: string,
    text: string,
): Promise<void> => {
    const key: FileKey = [game, index, file];
    await transact("readwrite", (instants) => instants.put(text, key));
};

// Deletes every file of a game. A function cannot be declared as delete, a
// keyword, so it is declared as deleteGame and exported as delete
const delete_ = async (game: string): Promise<void> => {
    await transact("readwrite", (instants) => instants.delete(keysOf(game)));
};

export {
    games,
    read,
    write,
    delete_ as delete
};
