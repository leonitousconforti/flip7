---
default: patch
---

# Show a loading screen while the web app starts

The web app says it is loading, with the spinner the app turns while it works,
from the first paint until .NET draws the menu, rather than leaving the page
blank while it downloads and starts. If .NET fails to download or start, the
page says why in its place.
