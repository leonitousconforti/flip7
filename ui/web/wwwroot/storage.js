// The games kept in the browser's IndexedDB, which every tab of the site
// shares: a record per instant, under its game's name and index, holding the
// instant as text. A record is written in one transaction, so an instant is
// kept whole or not at all.

const database = await new Promise((resolve, reject) => {
  const request = indexedDB.open("flip7", 1);
  request.onupgradeneeded = () => request.result.createObjectStore("instants");
  request.onsuccess = () => resolve(request.result);
  request.onerror = () => reject(request.error);
});

function transact(mode, act) {
  return new Promise((resolve, reject) => {
    const transaction = database.transaction("instants", mode);
    const request = act(transaction.objectStore("instants"));
    transaction.oncomplete = () => resolve(request.result);
    transaction.onerror = () => reject(transaction.error);
    transaction.onabort = () => reject(transaction.error);
  });
}

// The names of the games kept, one per line, in order. Keys sort by game and
// then index, so the cursor visits a game's first key and skips to the next
// game's
export function games() {
  return new Promise((resolve, reject) => {
    const names = [];
    const request = database.transaction("instants").objectStore("instants").openKeyCursor();

    request.onsuccess = () => {
      const cursor = request.result;

      if (cursor) {
        const [game] = cursor.key;
        names.push(game);
        cursor.continue([game, Infinity]);
      } else {
        resolve(names.join("\n"));
      }
    };

    request.onerror = () => reject(request.error);
  });
}

export async function exists(game, index) {
  return (await transact("readonly", (instants) => instants.count([game, index]))) > 0;
}

export async function read(game, index) {
  const text = await transact("readonly", (instants) => instants.get([game, index]));
  if (text === undefined) throw new Error(`${game} keeps no instant ${index}`);
  return text;
}

export async function keep(game, index, text) {
  await transact("readwrite", (instants) => instants.put(text, [game, index]));
}
