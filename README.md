# telega-bubbles

WeChat-style chat bubbles for [telega.el](https://github.com/zevlg/telega.el).

- **Outgoing**: right-aligned, avatar on the right, no own name, green bubble
- **Incoming**: left-aligned, avatar on the left, sender name + time, gray bubble
- **Grouped messages**: shared bubble width; avatar only on the first message

## Requirements

- Emacs 27.1+
- [telega](https://github.com/zevlg/telega.el)

## Install

Clone next to your Emacs config (or anywhere):

```bash
git clone https://github.com/guidao/telega-bubbles.git ~/.emacs.d/telega-bubbles
```

Then in your init:

```elisp
(add-to-list 'load-path (expand-file-name "telega-bubbles" user-emacs-directory))
(require 'telega-bubbles)
(telega-bubbles-mode 1)
```

With `use-package`:

```elisp
(use-package telega-bubbles
  :load-path "~/.emacs.d/telega-bubbles"
  :after telega
  :config
  (telega-bubbles-mode 1))
```

## Customize

| Variable / Face | Meaning |
| --- | --- |
| `telega-bubbles-padding` | Horizontal padding inside bubbles |
| `telega-bubbles-out` | Outgoing bubble background |
| `telega-bubbles-in` | Incoming bubble background |

```elisp
(setq telega-bubbles-padding 1)
(set-face-attribute 'telega-bubbles-out nil :background "#dcefd4")
(set-face-attribute 'telega-bubbles-in nil :background "#f0f0f0")
```

Tip: for intact avatars, keep telega’s gap workaround:

```elisp
(setq telega-avatar-workaround-gaps-for '(return t))
```

## Toggle

```elisp
M-x telega-bubbles-mode
```

## License

GPL-3.0-or-later
