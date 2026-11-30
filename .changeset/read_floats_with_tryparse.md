---
default: patch
---

# Read a strategy or targeting float with `Double.TryParse` alone

Strategy and targeting strings now also read a float with a leading plus sign,
such as `+0.5`, and NaN and Infinity in any case, such as `nan`. Everything
else they refused before is still refused.
