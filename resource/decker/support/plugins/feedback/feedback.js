/**
 * Plugin that adds a menu for viewers of the slides to give feedback and ask
 * questions. The menu is a native modal <dialog>.
 *
 * The handout plugin uses slideChanged() (to report the visible slide) and
 * getEngine() (to fetch all questions of the deck) of the plugin object.
 *
 * @author Henrik Tramberend
 * @author Sebastian Hauer (rewrite)
 */
import client from "./api-client.js";
import "../../vendor/purify.min.js"; // provides global DOMPurify

const printMode = /print-pdf/i.test(window.location.search);

// Refresh the deck-wide comment list on slide change at most this often, to
// pick up questions of others without a request per slide change
const DECK_REFRESH_MS = 30000;

// UI anchor of the open button
const POSITION = "TOP_RIGHT";

const LABELS = {
  en: {
    question_placeholder:
      "Type question, ⇧⏎ (Shift-Return) to enter. Use Markdown for formatting.",
    answer_placeholder:
      "Type answer, ⇧⏎ (Shift-Return) to enter. Use Markdown for formatting.",
    send_comment_label: "Send Message",
    send_comment_html: "Send<br>Message",
    send_error: "Your message could not be sent. Please try again.",
    action_error: "The action failed. Please try again.",
    delete_button: "Delete",
    cancel_button: "Cancel",
    interface: {
      open_label: "Open Feedback Menu",
      menu_title: "Questions",
      menu_close: "Close Feedback Menu",
      login_as_admin: "Login as Admin",
      logout_as_admin: "Logout as Admin",
      username_placeholder: "Admin username",
      password_placeholder: "Password",
      question_string: "Question(s)",
      cancel_edit: "Cancel editing",
    },
    question_container: {
      upvote: "Up-vote question",
      downvote: "Down-vote question",
      edit: "Edit question",
      delete: "Delete question",
      add: "Add answer",
      mark: "Mark as answered",
      reset: "Mark as not answered",
      answered: "Question has been answered",
      notanswered: "Question has not been answered",
      votes: "Up-Votes",
      question: "Question",
      confirm_delete: "Delete this question?",
      confirm_reset: "Delete all answers to this question?",
    },
    answer_container: {
      delete: "Delete answer",
      answer: "Answer",
      link: "Open link in new tab",
      confirm_delete: "Delete this answer?",
    },
  },
  de: {
    question_placeholder:
      "Frage hier eingeben und mit ⇧⏎ (Umschalt-Eingabe) absenden. Markdown kann zur Formatierung genutzt werden.",
    answer_placeholder:
      "Antwort hier eingeben und mit ⇧⏎ (Umschalt-Eingabe) absenden. Markdown kann zur Formatierung genutzt werden.",
    send_comment_label: "Nachricht senden",
    send_comment_html: "Nachricht<br>senden",
    send_error:
      "Die Nachricht konnte nicht gesendet werden. Bitte erneut versuchen.",
    action_error: "Die Aktion ist fehlgeschlagen. Bitte erneut versuchen.",
    delete_button: "Löschen",
    cancel_button: "Abbrechen",
    interface: {
      open_label: "Fragemenü öffnen",
      menu_title: "Fragen",
      menu_close: "Fragemenü schließen",
      login_as_admin: "Als Administrator einloggen",
      logout_as_admin: "Als Administrator abmelden",
      username_placeholder: "Admin-Benutzername",
      password_placeholder: "Passwort",
      question_string: "Frage(n)",
      cancel_edit: "Bearbeiten abbrechen",
    },
    question_container: {
      upvote: "Frage unterstützen",
      downvote: "Unterstützung zurücknehmen",
      edit: "Frage bearbeiten",
      delete: "Frage löschen",
      add: "Antwort hinzufügen",
      mark: "Als beantwortet markieren",
      reset: "Als unbeantwortet markieren",
      answered: "Frage wurde beantwortet",
      notanswered: "Frage wurde noch nicht beantwortet",
      votes: "Stimmen",
      question: "Frage",
      confirm_delete: "Diese Frage löschen?",
      confirm_reset: "Alle Antworten auf diese Frage löschen?",
    },
    answer_container: {
      delete: "Antwort löschen",
      answer: "Antwort",
      link: "Link in neuem Tab öffnen",
      confirm_delete: "Diese Antwort löschen?",
    },
  },
};

/* Module state, set up once in init() and createMenu() */
let reveal; // the Reveal instance
let l10n; // localized labels

// Connection to the feedback server: API client, deck ID, tokens
// (token.admin is set while logged in as admin)
const engine = { api: undefined, deckId: undefined, token: undefined };
let usertoken; // identifies this user as author and voter

let busy = false; // a send, action or login request is in flight

// Counters of issued requests, to discard outdated responses
let menuRequest = 0;
let slideMenuRequest = 0;

// All comments of the deck (without user specific data such as votes), for
// the slide menu badges and the open button badge while the menu is closed
let deckComments = [];
let deckCommentsTime = 0;

let mostRecentSlideID; // last slide reported by slideChanged()

// UI elements
let openButton; // opens the menu, placed in a UI anchor
let buttonBadge; // question count on the open button
let dialog; // the menu, a modal <dialog>
let menuBadge; // question count in the menu header
let closeButton;
let feedbackList; // <ul> of questions and answers
let errorBox; // error message above the text area
let inputWrapper; // text area and cancel button
let input; // the text area
let cancelButton; // cancels editing/answering
let sendButton;
const login = {
  form: undefined,
  username: undefined,
  password: undefined,
  button: undefined, // logs in, or out in admin mode
};

/* ---------------------------------------------------------------------------
 * Helpers
 */

/**
 * Comment and answer HTML comes from the server, rendered from user Markdown.
 * Sanitize it before inserting it into the page.
 */
function sanitize(html) {
  return DOMPurify.sanitize(html ?? "");
}

/**
 * Returns the link as URL if it is an http(s) link, undefined otherwise.
 */
function safeLink(link) {
  try {
    const url = new URL(link);
    return url.protocol === "http:" || url.protocol === "https:"
      ? url
      : undefined;
  } catch {
    return undefined;
  }
}

/**
 * Returns only the very basic url of the current window.
 */
function deckURL() {
  const url = new URL(window.location);
  url.hash = "";
  url.search = "";
  url.username = "";
  url.password = "";
  return url.toString();
}

function isAdmin() {
  return engine.token.admin != null;
}

function isOpen() {
  return dialog.open;
}

/**
 * True while editing or answering an existing comment.
 */
function isEditing() {
  return input.commentId != null;
}

/**
 * ID of the current slide. In handout mode, Reveal's current slide does not
 * change: the handout plugin reports the visible one via slideChanged().
 */
function currentSlideId() {
  if (
    document.documentElement.classList.contains("handout") &&
    mostRecentSlideID
  ) {
    return mostRecentSlideID;
  }
  return reveal.getCurrentSlide()?.id;
}

/* ---------------------------------------------------------------------------
 * Connection
 */

/**
 * Creates the engine object using the base as the URL to send messages to.
 * The deckId is a unique identifier that identifies this deck and can be set
 * in either the deck.yaml or the markdown of the deck.
 * @param {*} base A URL.
 * @param {*} deckId A unique id from deck.yaml or the deck markdown.
 */
function createEngine(base, deckId) {
  engine.deckId = deckId || deckURL();
  engine.api = new client(base);
  prepareEngine();
}

/**
 * Connects to the engine endpoint and fetches the usertoken and other
 * credentials. After a token was fetched, the connection is considered
 * established and we can create the interface.
 */
async function prepareEngine() {
  try {
    engine.token = await engine.api.getToken(engine.deckId);
    const setupInterface = async () => {
      createMenu();
      // The slide's list is loaded when the menu opens
      await requestSlideMenuUpdate();
    };
    if (reveal.isReady()) {
      await setupInterface();
    } else {
      reveal.addEventListener("ready", setupInterface);
    }
  } catch (error) {
    console.error("API function getToken() failed: ", error);
  }
}

/**
 * Takes the user token from an external login, from local storage, or
 * stores the random one from the server.
 */
function initializeUsertoken() {
  const localToken = window.localStorage.getItem("feedback-user-token");
  if (engine.token?.authorized) {
    // If you are logged in externally
    usertoken = engine.token.authorized;
    dialog.classList.add("authorized");
  } else if (localToken) {
    // If you already have a token in localstorage
    usertoken = localToken;
  } else {
    // If you have none of that, take a random token and save it to localstorage
    usertoken = engine.token.random;
    window.localStorage.setItem("feedback-user-token", usertoken);
  }
}

/* ---------------------------------------------------------------------------
 * Opening and closing
 */

/**
 * Opens the menu as modal dialog and updates its content.
 */
function openMenu() {
  if (isOpen()) return;
  dialog.showModal();
  requestMenuContent();
  openButton.setAttribute("aria-expanded", "true");
  closeButton.focus();
}

/**
 * Closes the menu and cleans up immediately. The close event runs onClose()
 * again, which covers native closing (ESC).
 */
function closeMenu() {
  if (!isOpen()) return;
  dialog.close();
  onClose();
}

/**
 * Cleanup after closing, idempotent. Also the dialog's close event handler.
 */
function onClose() {
  // close event is async: skip if the dialog was reopened in the meantime
  if (isOpen()) return;
  openButton.setAttribute("aria-expanded", "false");
}

/**
 * Keeps key events inside the open menu, so that Reveal and other plugins
 * (e.g. the handout's scrolling) do not react to them. Reveal is not
 * reconfigured for that, which would rebuild its slide backgrounds.
 */
function keepKeysInside(event) {
  if (isOpen()) event.stopPropagation();
}

/**
 * Reacts to a slide change of Reveal, or of the handout plugin.
 */
function slideChanged(slide) {
  if (!dialog) return; // not connected (yet)
  mostRecentSlideID = slide?.id;
  // An edit or answer belongs to a question of the previous slide
  if (isEditing()) clearTextArea();
  if (isOpen()) {
    requestMenuContent();
  } else {
    // No request while closed: badges from the deck-wide list, and the
    // previous slide's questions must not show up when opening
    clearQuestionList();
    updateBadgesFromDeck();
  }
  if (Date.now() - deckCommentsTime > DECK_REFRESH_MS) {
    requestSlideMenuUpdate();
  }
}

/* ---------------------------------------------------------------------------
 * Admin login
 */

/**
 * Switches the login form between login (fields + sign-in button) and admin
 * mode (only the sign-out button).
 */
function setAdminMode(admin) {
  const label = admin
    ? l10n.interface.logout_as_admin
    : l10n.interface.login_as_admin;
  login.form.classList.toggle("admin", admin);
  login.username.value = "";
  login.password.value = "";
  login.button.classList.toggle("fa-sign-in-alt", !admin);
  login.button.classList.toggle("fa-sign-out-alt", admin);
  login.button.title = label;
  login.button.setAttribute("aria-label", label);
}

/**
 * Leaves admin mode.
 */
function logout() {
  engine.token.admin = null;
  setAdminMode(false);
  // Answers and edits of others' questions need the admin token
  if (isEditing()) clearTextArea();
  requestMenuContent();
}

/**
 * Tries to perfom a login with the entered credentials.
 */
async function sendLogin() {
  // Not via required attributes: they would block the logout submit
  const empty = [login.username, login.password].find((field) => !field.value);
  if (empty) {
    empty.focus();
    return;
  }
  if (busy) return;
  busy = true;
  const credentials = {
    login: login.username.value,
    password: login.password.value,
    deck: engine.deckId,
  };
  try {
    login.password.classList.remove("error");
    const token = await engine.api.getLogin(credentials);
    engine.token.admin = token.admin;
    setAdminMode(true);
    requestMenuContent();
  } catch (error) {
    console.error(error);
    login.password.value = "";
    login.password.classList.add("error");
    login.password.focus();
  } finally {
    busy = false;
  }
}

/* ---------------------------------------------------------------------------
 * Text area: asking, editing, answering
 */

/**
 * Publishes a comment to the engine.
 * @param {*} event
 */
async function sendComment(event) {
  // Before any await, otherwise Shift+Enter already inserted a newline
  event.stopPropagation();
  event.preventDefault();

  // Ignore empty input and repeated sends while a request is in flight
  if (!input.value.trim() || busy) return;
  busy = true;
  showError();

  const slideId = currentSlideId();
  try {
    if (input.hasAttribute("answer")) {
      await engine.api.postAnswer(
        input.commentId,
        engine.token.admin,
        input.value,
        null
      );
    } else {
      await engine.api.submitComment(
        engine.deckId,
        slideId,
        engine.token.admin || usertoken,
        input.value,
        input.commentId,
        window.location.toString()
      );
    }
    clearTextArea();
    await requestMenuContent();
    await requestSlideMenuUpdate();
  } catch (error) {
    console.error(error);
    showError(l10n.send_error);
  } finally {
    busy = false;
  }
}

/**
 * Shows an error message above the text area (announced by screen readers),
 * or hides it if message is empty.
 */
function showError(message = "") {
  errorBox.textContent = message;
}

/**
 * Sets the text area mode: a new question (no comment), editing the question
 * comment, or answering it.
 */
function setInputMode({ comment = null, answer = false, value = "" } = {}) {
  input.value = value;
  input.commentId = comment?.id ?? null;
  input.toggleAttribute("answer", answer);
  input.placeholder = answer
    ? l10n.answer_placeholder
    : l10n.question_placeholder;
  input.ariaLabel = answer
    ? l10n.answer_container.answer
    : l10n.question_container.question;
  showError();
  inputWrapper.classList.toggle("editing", comment != null);
}

/**
 * Clears the text area and resets its state.
 */
function clearTextArea() {
  setInputMode();
}

/**
 * Cancels editing or answering, if active.
 */
function cancelEdit() {
  if (!isEditing()) return;
  clearTextArea();
  input.focus();
}

/**
 * Prepares the text area to answer a question.
 * @param {*} comment
 */
function answerQuestion(comment) {
  setInputMode({ comment, answer: true });
  input.focus();
}

/**
 * Prepares the text area to edit a question.
 * @param {*} comment
 */
function editQuestion(comment) {
  setInputMode({ comment, value: comment.markdown });
  input.focus();
}

/* ---------------------------------------------------------------------------
 * List actions
 */

/**
 * Runs a list action (vote, delete, mark), one at a time: clicks while a
 * request is in flight are ignored. Shows an error if it fails, and
 * re-renders the list either way (a failed action may be partially done).
 */
async function runAction(action, { refreshSlideMenu = true } = {}) {
  if (busy) return;
  busy = true;
  showError();
  try {
    await action();
  } catch (error) {
    console.error(error);
    showError(l10n.action_error);
  } finally {
    busy = false;
  }
  await requestMenuContent();
  if (refreshSlideMenu) await requestSlideMenuUpdate();
}

/**
 * Asks for confirmation of a deletion in Decker's dialog (the browser's
 * confirm() as fallback).
 * @returns A promise that resolves to true if confirmed
 */
async function confirmDelete(message) {
  if (!window.showWarningDialog) return confirm(message);
  const choice = await window.showWarningDialog(message, null, [
    { text: l10n.delete_button, value: "DELETE" },
    { text: l10n.cancel_button, value: "CANCEL" },
  ]);
  return choice.submit === "DELETE";
}

/**
 * Deletes the passed comment, after confirmation.
 * @param {*} comment
 */
async function deleteQuestion(comment) {
  if (!(await confirmDelete(l10n.question_container.confirm_delete))) return;
  return runAction(async () => {
    const token = engine.token.admin || usertoken;
    await engine.api.deleteComment(comment.id, token);
    if (input.commentId === comment.id) {
      clearTextArea();
    }
  });
}

/**
 * Deletes all answers to a comment, after confirmation. Stops at the first
 * failure.
 * @param {*} comment
 */
async function resetAnswers(comment) {
  if (!(await confirmDelete(l10n.question_container.confirm_reset))) return;
  return runAction(async () => {
    for (const answer of comment.answers) {
      await engine.api.deleteAnswer(answer.id, engine.token.admin);
    }
  });
}

/**
 * Deletes the passed answer, after confirmation.
 * @param {*} answer
 */
async function deleteAnswer(answer) {
  if (!(await confirmDelete(l10n.answer_container.confirm_delete))) return;
  return runAction(() =>
    engine.api.deleteAnswer(answer.id, engine.token.admin)
  );
}

/**
 * Marks a question as answered (does not need to have a written answer)
 * @param {*} comment
 */
function markQuestion(comment) {
  return runAction(() =>
    engine.api.postAnswer(comment.id, engine.token.admin)
  );
}

/**
 * Gives the comment a +1 or revokes it if this user has already done so.
 * @param {*} comment
 */
function voteComment(comment) {
  const vote = { comment: comment.id, voter: usertoken };
  return runAction(() => engine.api.voteComment(vote), {
    refreshSlideMenu: false,
  });
}

/* ---------------------------------------------------------------------------
 * Question list
 */

/**
 * Requests the questions of the current slide (with the user's votes) and
 * shows them in the menu.
 * @returns A promise that resolves when the update is finished
 */
async function requestMenuContent() {
  const slideId = currentSlideId();
  if (!slideId) {
    console.error("Can not determine the current slide.");
    return;
  }
  const request = ++menuRequest;
  try {
    const token = engine.token.admin || usertoken;
    const list = await engine.api.getComments(engine.deckId, slideId, token);
    // Responses may arrive out of order: only apply the latest request
    if (request !== menuRequest) return;
    updateMenuContent(list);
  } catch (error) {
    console.error(error);
  }
}

/**
 * Updates the badges of the open-button and the menu header.
 * @param {*} value
 * @param {*} answered
 */
function updateBadges(value, answered) {
  const label =
    value > 0
      ? `${l10n.interface.open_label}, ${value} ${l10n.interface.question_string}`
      : l10n.interface.open_label;
  buttonBadge.textContent = value;
  buttonBadge.setAttribute("data-count", value);
  openButton.title = label;
  openButton.ariaLabel = label;
  menuBadge.textContent = value;
  menuBadge.setAttribute("data-count", value);
  buttonBadge.classList.toggle("answered", answered);
  menuBadge.classList.toggle("answered", answered);
}

/**
 * Simply removes all visible questions (from the UI, not the engine)
 */
function clearQuestionList() {
  feedbackList.replaceChildren();
}

/**
 * Creates a question list item that represents a question.
 * @param {*} comment
 * @returns
 */
function createQuestionContainer(comment) {
  const text = l10n.question_container;

  const admin = isAdmin();
  const isAuthor = comment.author === usertoken;
  const isDeletable = admin || (isAuthor && comment.answers.length == 0);
  const isAnswered = comment.answers && comment.answers.length > 0;

  const template = document.createElement("template");
  template.innerHTML = String.raw`<li class="feedback-item" data-key="q${comment.id}">
  <div class="feedback-content">
    <span class="sr-only">${text.question}: </span>${sanitize(comment.html)}
  </div>
  <div class="feedback-controls">
    <div class="feedback-controls-wrapper">
      <span class="votes" title="${text.votes}" aria-hidden="true">${
        comment.votes > 0 ? comment.votes : ""
      }</span>
      <span class="sr-only">${comment.votes > 0 ? comment.votes : 0} ${
        text.votes
      }</span>
      <button class="${comment.didvote ? "fas" : "far"} fa-thumbs-up vote ${
      !isAuthor ? "canvote" : "cantvote"
    } ${comment.didvote ? "didvote" : ""}"
        title="${comment.didvote ? text.downvote : text.upvote}"
        aria-label="${comment.didvote ? text.downvote : text.upvote}"
        aria-disabled="${isAuthor}">
      </button>
      ${
        isDeletable
          ? `<button class="fas fa-edit feedback-edit-question-button" title="${text.edit}" aria-label="${text.edit}"></button>`
          : ""
      }
      ${
        isDeletable
          ? `<button class="fas fa-trash-alt feedback-delete-question-button" title="${text.delete}" aria-label="${text.delete}"></button>`
          : ""
      }
      ${
        admin
          ? `<button class="fa fa-reply feedback-answer-question-button" title="${text.add}" aria-label="${text.add}"></button>`
          : ""
      }
      ${
        isAnswered
          ? `<button class="far fa-check-circle answered feedback-reset-answers-button" title="${
              admin ? text.reset : text.answered
            }" aria-label="${admin ? text.reset : text.answered}" aria-disabled="${!admin}"></button>`
          : `<button class="far fa-circle notanswered feedback-mark-answered-button" title="${
              admin ? text.mark : text.notanswered
            }" aria-label="${admin ? text.mark : text.notanswered}" aria-disabled="${!admin}"></button>`
      }
    </div>
  </div>
</li>`;
  const question = template.content.firstElementChild;
  const onClick = (selector, handler) =>
    question
      .querySelector(selector)
      .addEventListener("click", () => handler(comment));
  if (!isAuthor) onClick(".vote", voteComment);
  if (isDeletable) {
    onClick(".feedback-edit-question-button", editQuestion);
    onClick(".feedback-delete-question-button", deleteQuestion);
  }
  // Marking needs the admin token, for others it only shows the state
  if (admin) {
    if (isAnswered) onClick(".feedback-reset-answers-button", resetAnswers);
    else onClick(".feedback-mark-answered-button", markQuestion);
    onClick(".feedback-answer-question-button", answerQuestion);
  }
  return question;
}

/**
 * Creates a question list item that represents an answer.
 * @param {*} answer
 * @returns
 */
function createAnswerContainer(answer) {
  const admin = isAdmin();
  const text = l10n.answer_container;
  const url = answer.link ? safeLink(answer.link) : undefined;
  const html = sanitize(answer.html);
  const template = document.createElement("template");
  template.innerHTML = String.raw`
      <li class="feedback-item answer" data-key="a${answer.id}">
        <div class="feedback-content">
          <span class="sr-only">${text.answer}: </span>${html}
        </div>
        <div class="feedback-controls">
          ${
            admin
              ? `
            <button class="fas fa-trash-alt feedback-delete-answer-button" title="${text.delete}" aria-label="${text.delete}">
            </button>`
              : ""
          }
          ${
            url
              ? `
            <a href="${url}" target="_blank" rel="noopener noreferrer" aria-label="${text.link}">
              <i class="fas fa-external-link-alt" aria-hidden="true"></i>
            </a>`
              : ""
          }
        </div>
      </li>`;
  const item = template.content.firstElementChild;
  if (admin) {
    item
      .querySelector(".feedback-delete-answer-button")
      .addEventListener("click", () => deleteAnswer(answer));
  }
  return item;
}

/**
 * Updates the question menu content with the question list.
 * @param {*} list
 */
function updateMenuContent(list) {
  const allAnswered = list.every((comment) => comment.answers?.length > 0);
  updateBadges(list.length, allAnswered);

  const focus = saveListFocus();
  const scrollTop = feedbackList.scrollTop;
  clearQuestionList();

  // re-fill question container
  for (const comment of list) {
    feedbackList.appendChild(createQuestionContainer(comment));
    for (const answer of comment.answers) {
      feedbackList.appendChild(createAnswerContainer(answer));
    }
  }
  feedbackList.firstElementChild?.setAttribute("tabindex", "0");
  for (const button of feedbackList.querySelectorAll("button")) {
    button.setAttribute("tabindex", "-1");
  }
  window.MathJax?.typeset?.([feedbackList]);
  // Keep the position when re-rendering after an action in the list
  feedbackList.scrollTop = focus ? scrollTop : 0;
  restoreListFocus(focus);
}

/**
 * Remembers which list item (and which of its buttons) has focus, since
 * re-rendering the list would drop it.
 */
function saveListFocus() {
  const item = document.activeElement?.closest("li");
  if (!item || !feedbackList.contains(item)) return null;
  const buttons = [...item.querySelectorAll(".feedback-controls button")];
  return {
    key: item.dataset.key,
    index: [...feedbackList.children].indexOf(item),
    button: buttons.indexOf(document.activeElement),
  };
}

/**
 * Focuses the remembered item and button again. If the item is gone
 * (deleted), focuses the item now at its position, or the text area if the
 * list is empty.
 */
function restoreListFocus(saved) {
  if (!saved) return;
  const items = [...feedbackList.children];
  let item = items.find((i) => i.dataset.key === saved.key);
  let button;
  if (item) {
    button = item.querySelectorAll(".feedback-controls button")[saved.button];
  } else {
    item = items[Math.min(saved.index, items.length - 1)];
  }
  if (!item) {
    input.focus();
    return;
  }
  // roving tabindex: only the focused item is tabbable
  for (const i of items) i.removeAttribute("tabindex");
  item.setAttribute("tabindex", "0");
  if (button) enterControls(item, button);
  else item.focus();
}

/**
 * Makes the item's buttons tabbable and focuses one of them (the first by
 * default). They become untabbable again when focus leaves them.
 */
function enterControls(item, button) {
  const controls = item.querySelector(".feedback-controls");
  const buttons = controls.querySelectorAll("button");
  if (buttons.length === 0) return false;
  const onFocusOut = (event) => {
    if (controls.contains(event.relatedTarget)) return;
    controls.removeEventListener("focusout", onFocusOut);
    for (const b of buttons) b.setAttribute("tabindex", "-1");
  };
  controls.addEventListener("focusout", onFocusOut);
  for (const b of buttons) b.removeAttribute("tabindex");
  (button ?? buttons[0]).focus();
  return true;
}

/**
 * Keyboard navigation in the list: arrows move between items (roving
 * tabindex), Enter moves into an item's buttons, Escape back to the item,
 * Tab cycles through the item's buttons.
 */
function onListKeydown(event) {
  const active = document.activeElement;
  const onItem = active?.tagName === "LI";
  const onButton = active?.tagName === "BUTTON";
  const firstItem = feedbackList.firstElementChild;
  const lastItem = feedbackList.lastElementChild;
  const changeFocus = (element) => {
    active.removeAttribute("tabindex");
    element.setAttribute("tabindex", "0");
    element.focus();
  };
  if (event.key === "ArrowDown" && onItem) {
    changeFocus(active === lastItem ? firstItem : active.nextElementSibling);
  }
  if (event.key === "ArrowUp" && onItem) {
    changeFocus(
      active === firstItem ? lastItem : active.previousElementSibling
    );
  }
  if (event.key === "Enter" && onItem) {
    if (enterControls(active)) event.preventDefault();
  }
  if (event.key === "Escape" && onButton) {
    active.closest("li").focus();
    event.preventDefault();
    event.stopPropagation();
  }
  if (event.key === "Tab" && onButton) {
    const controls = active.closest(".feedback-controls");
    const buttons = controls.querySelectorAll("button");
    const firstButton = buttons[0];
    const lastButton = buttons[buttons.length - 1];
    if (active === lastButton && !event.shiftKey) {
      firstButton.focus();
      event.preventDefault();
      event.stopPropagation();
    }
    if (active === firstButton && event.shiftKey) {
      lastButton.focus();
      event.preventDefault();
      event.stopPropagation();
    }
  }
}

/* ---------------------------------------------------------------------------
 * Deck-wide list: slide menu badges, handout
 */

/**
 * Requests all questions of the deck, to update the slide menu badges, the
 * open button badge (while the menu is closed) and the handout.
 * @returns Promise that resolves when the update is finished
 */
async function requestSlideMenuUpdate() {
  const request = ++slideMenuRequest;
  deckCommentsTime = Date.now();
  try {
    const list = await engine.api.getComments(engine.deckId);
    // Responses may arrive out of order: only apply the latest request
    if (request !== slideMenuRequest) return;
    deckComments = list;
    updateSlideMenu(list);
    // The handout shows all questions below their slides
    const handout = reveal.getPlugin("handout");
    if (handout?.isActive?.()) handout.updateFeedback?.(list);
    // While open, the menu's own list keeps the badges up to date
    if (!isOpen()) updateBadgesFromDeck();
  } catch (error) {
    console.error(error);
  }
}

/**
 * Updates the badges for the current slide from the deck-wide list.
 */
function updateBadgesFromDeck() {
  const slideId = currentSlideId();
  const list = deckComments.filter((c) => c.slide === slideId);
  updateBadges(
    list.length,
    list.every((c) => c.answers?.length > 0)
  );
}

/**
 * Counts the questions for each slide and adds a badge in the slide menu.
 * @param {*} list
 */
function updateSlideMenu(list) {
  const menuPlugin = reveal.getPlugin("decker-menu");
  // The menu plugin may be disabled or not built (print mode)
  if (!menuPlugin?.getSlideList) return;
  for (const item of menuPlugin.getSlideList()) {
    item.removeAttribute("data-questions");
    item.removeAttribute("data-answered");
  }
  for (const comment of list) {
    const slideID = comment.slide;
    if (!document.getElementById(slideID)) {
      console.warn("Could not find slide with ID: " + slideID);
      continue;
    }
    const item = menuPlugin.getListItemByID(slideID);
    if (!item) continue;
    const questions = item.hasAttribute("data-questions")
      ? parseInt(item.getAttribute("data-questions"))
      : 0;
    const answered = item.hasAttribute("data-answered")
      ? item.getAttribute("data-answered") === "true"
      : true;
    item.setAttribute("data-questions", questions + 1);
    item.setAttribute("data-answered", answered && comment.answers.length > 0);
  }
}

/* ---------------------------------------------------------------------------
 * Setup
 */

/**
 * Sets up the whole interface: the open button and the menu dialog.
 */
function createMenu() {
  const text = l10n.interface;
  const buttonTemplate = document.createElement("template");
  buttonTemplate.innerHTML = String.raw`<button class="fa-button open-button" title="${text.open_label}" aria-label="${text.open_label}" aria-controls="feedback-menu" aria-haspopup="dialog" aria-expanded="false">
      <span class="feedback-button"></span>
      <div class="feedback-badge"></div>
    </button>`;

  const menuTemplate = document.createElement("template");
  menuTemplate.innerHTML = String.raw`<dialog id="feedback-menu" class="feedback-menu" aria-labelledby="feedback-title">
      <div class="feedback-header">
        <div class="counter">0</div>
        <div id="feedback-title" class="feedback-title">${text.menu_title}</div>
        <button class="fa-button feedback-close fas fa-times-circle" title="${text.menu_close}" aria-label="${text.menu_close}">
        </button>
      </div>
      <ul class="feedback-list"></ul>
      <div id="feedback-error" class="feedback-error" role="alert"></div>
      <div class="feedback-question-input">
        <div class="feedback-input-wrapper">
          <textarea aria-describedby="feedback-error" placeholder="${l10n.question_placeholder}" aria-label="${l10n.question_container.question}"></textarea>
          <button class="fa-button fas fa-times feedback-cancel-button" title="${text.cancel_edit}" aria-label="${text.cancel_edit}"></button>
        </div>
        <button class="feedback-send-button" aria-label="${l10n.send_comment_label}"><span class="fas fa-paper-plane"></span><span>${l10n.send_comment_html}</span></button>
      </div>
      <div class="feedback-footer">
        <form class="feedback-credentials">
          <input id="feedback-username" name="username" autocomplete="username" placeholder="${text.username_placeholder}" aria-label="${text.username_placeholder}">
          <input id="feedback-password" name="password" autocomplete="current-password" placeholder="${text.password_placeholder}" aria-label="${text.password_placeholder}" type="password">
          <button id="feedback-login-send" type="submit" class="fa-button fas fa-sign-in-alt" title="${text.login_as_admin}" aria-label="${text.login_as_admin}"></button>
        </form>
      </div>
    </dialog>`;

  /* Setup references */

  openButton = buttonTemplate.content.firstChild;
  buttonBadge = openButton.querySelector(".feedback-badge");
  dialog = menuTemplate.content.firstChild;
  menuBadge = dialog.querySelector(".counter");
  closeButton = dialog.querySelector(".feedback-close");
  feedbackList = dialog.querySelector(".feedback-list");
  errorBox = dialog.querySelector(".feedback-error");
  inputWrapper = dialog.querySelector(".feedback-input-wrapper");
  input = inputWrapper.querySelector("textarea");
  cancelButton = dialog.querySelector(".feedback-cancel-button");
  sendButton = dialog.querySelector(".feedback-send-button");
  login.form = dialog.querySelector(".feedback-credentials");
  login.username = dialog.querySelector("#feedback-username");
  login.password = dialog.querySelector("#feedback-password");
  login.button = dialog.querySelector("#feedback-login-send");

  /* Add EventListeners */

  openButton.addEventListener("click", openMenu);
  closeButton.addEventListener("click", closeMenu);
  sendButton.addEventListener("click", sendComment);
  cancelButton.addEventListener("click", cancelEdit);
  input.addEventListener("input", () => showError());
  input.addEventListener("keydown", (event) => {
    if (event.key === "Enter" && event.shiftKey) {
      sendComment(event);
    }
    // Esc cancels editing/answering first, closes the dialog otherwise
    if (event.key === "Escape" && isEditing()) {
      event.preventDefault();
      event.stopPropagation();
      cancelEdit();
    }
  });

  login.password.addEventListener("input", () =>
    login.password.classList.remove("error")
  );

  // Enter in either field or the button submits the form: login, or logout
  // in admin mode (then only the button is shown)
  login.form.addEventListener("submit", (event) => {
    event.preventDefault();
    if (isAdmin()) logout();
    else sendLogin();
  });

  reveal.addEventListener("slidechanged", (event) => {
    slideChanged(event.currentSlide);
  });

  feedbackList.addEventListener("keydown", onListKeydown);
  dialog.addEventListener("keydown", keepKeysInside);
  dialog.addEventListener("keypress", keepKeysInside);

  /* Trap focus inside Menu: wrap from the last element to the first */

  login.button.addEventListener("keydown", (event) => {
    if (event.key === "Tab" && !event.shiftKey) {
      event.preventDefault();
      closeButton.focus();
    }
  });
  closeButton.addEventListener("keydown", (event) => {
    if (event.key === "Tab" && event.shiftKey) {
      event.preventDefault();
      login.button.focus();
    }
  });

  /* Cleanup on every close, including native ESC */

  dialog.addEventListener("close", onClose);

  /* Close on click on the backdrop (reported as click on the dialog itself) */

  dialog.addEventListener("click", (event) => {
    if (event.target !== dialog) return;
    const r = dialog.getBoundingClientRect();
    const inside =
      event.clientX >= r.left &&
      event.clientX <= r.right &&
      event.clientY >= r.top &&
      event.clientY <= r.bottom;
    if (!inside) closeMenu();
  });

  /* Place Button in UI */

  if (reveal.hasPlugin("ui-anchors")) {
    reveal.getPlugin("ui-anchors").placeButton(openButton, POSITION);
  }
  document.body.prepend(dialog);

  /* Finish setup before presentation */

  initializeUsertoken();
}

const plugin = () => ({
  id: "feedback",

  // Called by the handout plugin with the slide visible in handout mode
  slideChanged,

  // Used by the handout plugin to fetch all questions of the deck
  getEngine: () => engine,

  init(deck) {
    if (printMode) return;
    reveal = deck;
    l10n = LABELS[Decker.uiLanguage()] ?? LABELS.en;

    const config = reveal.getConfig().feedback;
    const url = config?.server || config?.["base-url"];
    const id = config?.deckID || config?.["deck-id"];
    if (url) createEngine(url, id);
  },
});

export default plugin;
