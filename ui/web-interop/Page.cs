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

    /// <summary>
    /// A file of the instant at an index of a game, or null when it is not
    /// kept.
    /// </summary>
    [JSImport("globalThis.flip7.read")]
    public static partial Task<string?> Read(string game, int index, string file);

    /// <summary>
    /// Keeps a file of the instant at an index of a game, in place of what it
    /// held.
    /// </summary>
    [JSImport("globalThis.flip7.write")]
    public static partial Task Write(string game, int index, string file, string text);

    /// <summary>Forgets a game: every instant of it kept.</summary>
    [JSImport("globalThis.flip7.forget")]
    public static partial Task Delete(string game);
}
