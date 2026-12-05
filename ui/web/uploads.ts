// The files dropped on the page or chosen in its file dialog, newest first
const offered: File[] = [];

// The extensions a file dialog's accept names, such as ".fsx,.fs"
const extensions = (accept: string): string[] => accept.split(",");

// What the file dialog for the files with the extensions accept names is
// listed as, first among the files at hand
const dialog = (accept: string): string =>
    `choose a ${extensions(accept).join(" or ")} file, or drop one on the page`;

// Whether a file has one of the extensions accept names, whatever their case
const accepts = (accept: string, file: File): boolean =>
    extensions(accept).some((extension) =>
        file.name.toLowerCase().endsWith(extension.toLowerCase()),
    );

// Keeps files at hand, newest first, each in place of any of its name before
const offer = (files: Iterable<File>): void => {
    for (const file of files) {
        const older = offered.findIndex((kept) => kept.name === file.name);

        if (older >= 0) {
            offered.splice(older, 1);
        }

        offered.unshift(file);
    }
};

// A file dropped anywhere on the page is kept at hand, rather than opened by
// the browser in place of the page, to be listed for the extensions it has
window.addEventListener("dragover", (event) => event.preventDefault());
window.addEventListener("drop", (event) => {
    event.preventDefault();
    offer(Array.from(event.dataTransfer?.files ?? []));
});

// Opens the file dialog for a file with the extensions accept names, and
// answers the file chosen, or null once the dialog is closed with none. A
// browser opens the dialog only while a key press or click is fresh, as the
// one that asked for it still is
const choose = (accept: string): Promise<File | null> => {
    return new Promise((resolve, reject) => {
        const input = document.createElement("input");
        input.type = "file";
        input.accept = accept;
        input.style.cssText = "position: fixed; opacity: 0; pointer-events: none";
        document.body.append(input);

        const settle = (file: File | null): void => {
            input.remove();

            if (file !== null) {
                offer([file]);
            }

            resolve(file);
        };

        input.addEventListener("change", () => settle(input.files?.[0] ?? null));
        input.addEventListener("cancel", () => settle(null));

        try {
            input.showPicker();
        } catch (error) {
            input.remove();
            reject(error);
        }
    });
};

// A file's bytes, in base64
const base64 = (file: File): Promise<string> => {
    return new Promise((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve((reader.result as string).split(",")[1] ?? "");
        reader.onerror = () => reject(reader.error);
        reader.readAsDataURL(file);
    });
};

// The names of the files at hand with any of the extensions accept names, as a
// JSON array: the file dialog, then the files kept at hand
const uploads = (accept: string): Promise<string> => {
    return Promise.resolve(
        JSON.stringify([
            dialog(accept),
            ...offered
                .filter((file) => accepts(accept, file))
                .map((file) => file.name),
        ]),
    );
};

// A file at hand, by the extensions accept names and its name, as JSON of its
// name and its bytes in base64, or null when it is the file dialog, closed with
// none chosen
const upload = async (accept: string, name: string): Promise<string | null> => {
    const file =
        name === dialog(accept)
            ? await choose(accept)
            : offered.find((kept) => kept.name === name);

    if (file === undefined) {
        throw new Error(`No file named ${name} is at hand`);
    }

    if (file === null) {
        return null;
    }

    return JSON.stringify({ name: file.name, bytes: await base64(file) });
};

export { uploads, upload };
