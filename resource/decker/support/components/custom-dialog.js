/*
 * Modal dialogs with a title, optional content and a row of buttons:
 *
 *   const choice = await window.showWarningDialog(title, content, options);
 *   if (choice.submit === "DELETE") ...
 *
 * - showInfoDialog, showErrorDialog: default option OK (value "OK")
 * - showWarningDialog, showQuestionDialog: default options OK and Cancel
 *   (values "SUBMIT" and "CANCEL")
 * - The kind of dialog sets the border color and the icon.
 * - content: an element (e.g. form fields) or null
 * - options: [{ text, value }, ...], the first is the default action (focused
 *   unless the content has a form field), the last the cancel action
 * - The promise resolves to the values of form fields in the content, plus
 *   `submit`: the value of the chosen button.
 * - Enter activates the focused button or link; elsewhere (e.g. in an input
 *   field) the first option. Escape, or closing the dialog by other means,
 *   picks the last option.
 *
 * showDialog(title, content, options, severity) also offers the severities
 * "alert" and "success"; showInformation and showChoice are deprecated.
 *
 * A plain <dialog>, not a customized built-in element (<dialog is=...>),
 * which Safari does not support.
 */

const LABELS = {
  en: { submit: "OK", deny: "Cancel" },
  de: { submit: "OK", deny: "Abbrechen" },
};

let dialogCount = 0;

function labels() {
  return LABELS[window.Decker?.uiLanguage?.()] ?? LABELS.en;
}

/**
 * Collects the values of the form's fields, repeated names as arrays.
 */
function collectFormData(form) {
  const result = {};
  new FormData(form).forEach((value, key) => {
    if (!(key in result)) {
      result[key] = value;
    } else if (Array.isArray(result[key])) {
      result[key].push(value);
    } else {
      result[key] = [result[key], value];
    }
  });
  return result;
}

function openDialog({ title, content, options, severity }) {
  const l10n = labels();
  options ??= [
    { text: l10n.submit, value: "SUBMIT" },
    { text: l10n.deny, value: "CANCEL" },
  ];
  if (options.length < 1) {
    return Promise.reject(new Error("A dialog needs at least one option."));
  }

  return new Promise((resolve) => {
    const dialog = document.createElement("dialog");
    dialog.className = "multi-dialog-container";
    // the severity class sets border color and icon (components.css)
    if (severity) dialog.classList.add(severity);
    dialog.tabIndex = -1;

    const form = document.createElement("form");
    form.method = "dialog";
    dialog.append(form);

    const fieldset = document.createElement("fieldset");
    fieldset.className = "multi-dialog-fieldset";
    form.append(fieldset);

    const legend = document.createElement("legend");
    legend.id = `multi-dialog-title-${++dialogCount}`;
    legend.className = "multi-dialog-message";
    legend.textContent = title;
    fieldset.append(legend);
    dialog.setAttribute("aria-labelledby", legend.id);

    if (content) fieldset.append(content);

    const buttonArea = document.createElement("div");
    buttonArea.className = "multi-dialog-buttons";
    fieldset.append(buttonArea);

    // Resolves once, with the given option, and removes the dialog
    let finished = false;
    const finish = (value) => {
      if (finished) return;
      finished = true;
      const result = collectFormData(form);
      result.submit = value;
      if (dialog.open) dialog.close();
      dialog.remove();
      resolve(result);
    };
    const first = options[0].value;
    const last = options[options.length - 1].value;

    for (const option of options) {
      const button = document.createElement("button");
      button.type = "button";
      button.className = "multi-dialog-button";
      button.textContent = option.text;
      button.value = option.value;
      button.addEventListener("click", () => finish(option.value));
      buttonArea.append(button);
    }

    dialog.addEventListener("keydown", (event) => {
      // modal: keep keys (e.g. arrows) from reaching Reveal behind the dialog
      event.stopPropagation();
      const target = event.target;
      if (event.key === "Enter") {
        // a focused button or link handles Enter itself, a text area inserts
        // a line break
        if (target.closest("button:not(:disabled), a[href], textarea")) return;
        event.preventDefault();
        finish(first);
      } else if (event.key === "Escape") {
        event.preventDefault();
        finish(last);
      } else if (event.key === "Tab") {
        // keep focus inside (Firefox lets it escape into the window)
        const focusable = [
          ...dialog.querySelectorAll(
            'button, [href], select, textarea, input:not([type="hidden"]), [tabindex]:not([tabindex="-1"])'
          ),
        ];
        if (focusable.length === 0) return;
        event.preventDefault();
        let index = focusable.indexOf(target);
        index = event.shiftKey ? index - 1 : index + 1;
        if (index < 0) index = focusable.length - 1;
        if (index >= focusable.length) index = 0;
        focusable[index].focus();
      }
    });

    // closed by other means (e.g. a close request of the browser)
    dialog.addEventListener("cancel", (event) => {
      event.preventDefault();
      finish(last);
    });
    dialog.addEventListener("close", () => finish(last));

    document.body.append(dialog);
    dialog.showModal();
    // focus the first form field of the content, otherwise the default button
    const field = fieldset.querySelector(
      'input:not([type="hidden"]), select, textarea'
    );
    (field || buttonArea.firstElementChild).focus();
  });
}

const okOnly = () => [{ text: labels().submit, value: "OK" }];

window.showInfoDialog = (title, content = null, options = null) =>
  openDialog({
    title,
    content,
    options: options ?? okOnly(),
    severity: "information",
  });

window.showErrorDialog = (title, content = null, options = null) =>
  openDialog({ title, content, options: options ?? okOnly(), severity: "error" });

window.showWarningDialog = (title, content = null, options = null) =>
  openDialog({ title, content, options, severity: "warning" });

window.showQuestionDialog = (title, content = null, options = null) =>
  openDialog({ title, content, options, severity: "question" });

// general form, also for the severities "alert" and "success"
window.showDialog = (title, content, options, severity) =>
  openDialog({ title, content, options, severity });

/** @deprecated use showInfoDialog */
window.showInformation = (title, content) =>
  window.showInfoDialog(title, content, [
    { text: labels().submit, value: "confirmed" },
  ]);

/** @deprecated use showQuestionDialog, or showWarningDialog */
window.showChoice = (title, options, severity = "question") =>
  openDialog({ title, content: null, options, severity });
