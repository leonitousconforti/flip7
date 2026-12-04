---
default: patch
---

# Go to Flip7's source from an editor

The package carries its PDB beside the DLL, and the PDB names each source file
as the DLL names the declarations in it, so going to a definition in Flip7 from
an editor, Ionide in VS Code among them, opens the source the package was built
from through Source Link.
