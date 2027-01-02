---
title: How to use dialogs
---

# Enable usage

The deck template needs to contain.

`<script type="module" src="$decker-support-dir$/components/custom-dialog.js"></script>`

The deck templates of decker (also used by mono), tudo and mario contain it.

# Dialog functions

Each returns a promise with the response of the user. The kind of dialog
decides the border color and the icon in the top left corner.

| Function | Color, icon | Default options |
|---|---|---|
| `window.showInfoDialog(title, [content], [options])` | `--color-info` (teal-ish), circled "i" | OK (`"OK"`) |
| `window.showQuestionDialog(title, [content], [options])` | `--color-question` (blue-ish), circled question mark | OK (`"SUBMIT"`), Cancel (`"CANCEL"`) |
| `window.showWarningDialog(title, [content], [options])` | `--color-warn` (yellow-ish), triangle with exclamation mark | OK (`"SUBMIT"`), Cancel (`"CANCEL"`) |
| `window.showErrorDialog(title, [content], [options])` | `--color-error` (red-ish), circled cross | OK (`"OK"`) |

``` javascript
const choice = await window.showWarningDialog("Clear whiteboard", note, [
  { text: "This slide", value: "SLIDE" },
  { text: "All slides", value: "ALL" },
  { text: "Cancel", value: "CANCEL" },
]);
if (choice.submit === "SLIDE") clearSlide();
```

More information about the parameters in the subslides.

# title {.sub}

A short message displayed at the top of the dialog. The dialog is at most
40rem (or 90% of the window) wide.

# content {.sub}

Optional content (an element) shown below the title, or `null`.

Form elements will have their values returned by the callback using their names.
If multiple form elements have the same name, values with the same name will be returned as an array.
The name `submit` is reserved as the result of the option chosen to close the dialog with.

# options {.sub}

An array of objects with the keys `text` and `value`. The `text` is the label of
a button, the `value` is returned in the `submit` key of the response when that
button is chosen.

- The first option is the default: its button is focused when the dialog opens
  (unless the content has a form field), and **Enter** in a form field picks
  it.
- The last option is the cancel action: **Escape**, or closing the dialog by
  other means, picks it.

# showDialog

`window.showDialog(title, content, options, severity)`

The general form of the functions above, for a severity that is computed, or
one of the two without their own function:

- `alert`: `--color-alert` (orange-ish), circled exclamation mark
- `success`: `--color-success` (green-ish), circled check mark

Without a severity, the border uses `--color-info` and there is no icon.
Without options, the dialog shows OK (`"SUBMIT"`) and Cancel (`"CANCEL"`).

# Deprecated

- `window.showInformation(title, [content])`: use `showInfoDialog`. Shows OK
  with the value `"confirmed"`.
- `window.showChoice(title, options, [severity])`: use `showQuestionDialog` or
  `showWarningDialog`. The severity is `"question"` by default.
