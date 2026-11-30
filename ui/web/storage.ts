// The games kept in the browser's IndexedDB, which every tab of the site
// shares: a record per instant, under its game's name and index, holding the
// instant as BrowserPersistence.fs writes it in JSON. A record is written in
// one transaction, so an instant is kept whole or not at all.

// An instant's key: its game's name and its index in the game
type InstantKey = [game: string, index: number];

// An instant, parsed from the JSON BrowserPersistence.fs writes
type Instant = { [field: string]: unknown };

const database = await new Promise<IDBDatabase>((resolve, reject) => {
  const request = indexedDB.open("flip7", 4);

  // Earlier versions kept instants in shapes of their own, so their games are
  // dropped rather than read
  request.onupgradeneeded = () => {
    const opened = request.result;
    if (opened.objectStoreNames.contains("instants")) opened.deleteObjectStore("instants");
    opened.createObjectStore("instants");
  };

  request.onsuccess = () => resolve(request.result);
  request.onerror = () => reject(request.error);
});

function transact<T>(mode: IDBTransactionMode, act: (instants: IDBObjectStore) => IDBRequest<T>): Promise<T> {
  return new Promise((resolve, reject) => {
    const transaction = database.transaction("instants", mode);
    const request = act(transaction.objectStore("instants"));
    transaction.oncomplete = () => resolve(request.result);
    transaction.onerror = () => reject(transaction.error);
    transaction.onabort = () => reject(transaction.error);
  });
}

// The names of the games kept, in order, as a JSON array. Keys sort by game
// and then index, so the cursor visits a game's first key and skips to the
// next game's
export function games(): Promise<string> {
  return new Promise((resolve, reject) => {
    const names: string[] = [];
    const request = database.transaction("instants").objectStore("instants").openKeyCursor();

    request.onsuccess = () => {
      const cursor = request.result;

      if (cursor) {
        const [game] = cursor.key as InstantKey;
        names.push(game);
        cursor.continue([game, Infinity]);
      } else {
        resolve(JSON.stringify(names));
      }
    };

    request.onerror = () => reject(request.error);
  });
}

export async function exists(game: string, index: number): Promise<boolean> {
  const key: InstantKey = [game, index];
  return (await transact("readonly", (instants) => instants.count(key))) > 0;
}

export async function read(game: string, index: number): Promise<string> {
  const key: InstantKey = [game, index];
  const instant: Instant | undefined = await transact("readonly", (instants) => instants.get(key));
  if (instant === undefined) throw new Error(`${game} keeps no instant ${index}`);
  return JSON.stringify(instant);
}

export async function keep(game: string, index: number, json: string): Promise<void> {
  const key: InstantKey = [game, index];
  const instant: Instant = JSON.parse(json);
  await transact("readwrite", (instants) => instants.put(instant, key));
}
