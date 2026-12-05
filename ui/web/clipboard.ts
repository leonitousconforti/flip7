// Puts text on the clipboard, saying whether it could
const copy = (text: string): Promise<boolean> => {
    return navigator.clipboard.writeText(text).then(
        () => true,
        () => false,
    );
};

export { copy };
