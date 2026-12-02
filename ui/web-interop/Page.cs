using System.Runtime.InteropServices.JavaScript;
using System.Runtime.Versioning;
using System.Threading.Tasks;

namespace Flip7.UI.Web;

/// <summary>
/// The page's terminal (ui/web/terminal.ts) and storage (ui/web/storage.ts),
/// which main.ts puts on globalThis.flip7. They are declared in C# because only
/// C# runs the generator that writes how each call reaches JavaScript.
/// </summary>
[SupportedOSPlatform("browser")]
public static partial class Page
{
    /// <summary>Draws a frame on the canvas.</summary>
    [JSImport("globalThis.flip7.show")]
    public static partial void Show(string frame);

    /// <summary>
    /// The next key press, as JSON: its <c>key</c>, <c>char</c> and
    /// <c>modifiers</c>.
    /// </summary>
    [JSImport("globalThis.flip7.nextKey")]
    public static partial Task<string> NextKey();

    /// <summary>The names of the games kept, as a JSON array.</summary>
    [JSImport("globalThis.flip7.games")]
    public static partial Task<string> Games();

    /// <summary>Whether the instant at an index of a game is kept.</summary>
    [JSImport("globalThis.flip7.exists")]
    public static partial Task<bool> Exists(string game, int index);

    /// <summary>
    /// The files of the instant at an index of a game, as a JSON object of each
    /// file's name to its text.
    /// </summary>
    [JSImport("globalThis.flip7.read")]
    public static partial Task<string> Read(string game, int index);

    /// <summary>
    /// Keeps the files of the instant at an index of a game, in place of any it
    /// had, given as a JSON object of each file's name to its text.
    /// </summary>
    [JSImport("globalThis.flip7.keep")]
    public static partial Task Keep(string game, int index, string files);

    /// <summary>Forgets a game: every instant of it kept.</summary>
    [JSImport("globalThis.flip7.forget")]
    public static partial Task Delete(string game);
}
