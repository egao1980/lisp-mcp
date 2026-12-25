---
system: lisp-mcp
test-system: lisp-mcp/tests
brief: README.md
---

Slice (lisp-mcp#151): `ui-capture` returns an image-protocol capture as MCP image content.

- `define-tool` bodies may return a second value: a list of extra MCP content blocks (JSON objects, as `mcp:json-object` makes them), sent after the text block (e.g. through `mcp:tool-result`). Text-only tools are unchanged. Output limits cut the text only. A call that turns into a job keeps its text only.
- `ui-capture`, in the image: when `stack-image:image-p` holds for the capture (image-protocol loaded there, looked up by name; lisp-mcp gets no ASDF dependency on image-protocol), encode it with `stack-image:encode-image capture :png`. Result: text `Captured <path>: <W>x<H> PNG, <N> bytes`, plus an image block (`type` "image", `mimeType` "image/png", `data` base64 of the PNG). How the bytes travel from the image is the solver's choice. Base64 comes from a cl-stack library, with no private codec.
- An `image-error` from `encode-image` (no PNG encoder): one text block that says so and includes "PNG", with no image block and no tool error.
- Any other capture: printed as today (`ui-capture-needs-the-capability` stays green).
- Existing tests stay green.

Locked: the README `ui-capture` bullet "Image content (#151)"; tests/ui-capture-test.lisp (`ui-capture-returns-image-content`, `ui-capture-without-a-png-encoder`, `define-tool-returns-content-blocks`); "image-backend-lisp" under `:cl-repo :ci :with` and the `ui-capture-test` component in lisp-mcp.asd. Version 0.29.0 in lisp-mcp.asd (the `lisp-mcp` system, now 0.28.0).

Known: image-backend-lisp 0.1.0 encodes a 4x4 RGBA image to a 75-byte PNG; with no backend registered `encode-image` signals `image-unsupported-format` (an `image-error`).
