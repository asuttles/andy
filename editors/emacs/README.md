# Andy Emacs mode

`andy-mode.el` is a small, dependency-free Emacs major mode for Andy source
files (`.andy`).

## Features

- Syntax highlighting for Andy keywords, types, numeric literals, strings,
  `//` comments, function declarations, and function calls.
- Highlighting for the current built-in functions:
  `floor`, `int2float`, `float2int`, `setSigDigits`, and `setFieldSize`.
- Structural indentation using three spaces by default.
- Emacs comment commands (`M-;`, `M-x comment-region`, etc.).
- Automatic activation for files ending in `.andy`.

The mode is intentionally lightweight. It is not a full parser, and its
indentation rules track Andy's `begin`/`end` and `switch`/`end` structure.
As the language grammar evolves, the mode can evolve with it.

## Install from an Andy Git checkout

Clone Andy, then add the Emacs mode directory to your Emacs load path. For
example, if the repository is at `~/projects/andy`, put this in your Emacs
configuration (`init.el` or a file loaded by it):

```elisp
(add-to-list 'load-path "~/projects/andy/editors/emacs")
(require 'andy-mode)
```

Now opening a `.andy` file should activate `andy-mode` automatically.

If you keep the repository somewhere else, change the path accordingly.
Because this loads the file directly from the checkout, pulling updates to
Andy also updates the mode the next time Emacs loads it.

## Optional: customize indentation and built-ins

```elisp
(setq andy-indent-offset 3)

(setq andy-builtin-functions
      '("floor" "int2float" "float2int"
        "setSigDigits" "setFieldSize" "myOtherBuiltin"))
```

`andy-indent-offset` controls indentation width. The built-in list is
provided as a customization point; add or remove names as your compiler's
built-in function set changes.

## Optional: byte compile

From Emacs, visit `andy-mode.el` and run:

```text
M-x byte-compile-file
```

Or from a shell with Emacs installed:

```sh
emacs -Q --batch -f batch-byte-compile andy-mode.el
```

The generated `.elc` file is optional and should generally not be committed
to the Andy repository.
