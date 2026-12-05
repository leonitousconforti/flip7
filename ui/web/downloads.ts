// Has the browser download bytes as a file under a name, as clicking a link to
// them does. The file is typed as plain bytes, which a browser saves rather
// than shows, whatever the file is. The bytes arrive copied out of the
// runtime's memory, which its threads share, since a Blob is only made from
// memory no thread shares. The link's address is let go of a minute later, by
// when the download has long started
const download = (name: string, bytes: Uint8Array<ArrayBuffer>): void => {
    const file = new Blob([bytes], { type: "application/octet-stream" });
    const address = URL.createObjectURL(file);
    const link = document.createElement("a");
    link.href = address;
    link.download = name;
    link.click();
    setTimeout(() => URL.revokeObjectURL(address), 60_000);
};

export { download };
