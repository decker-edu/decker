/**
 * Plugin that adds a menu for viewers of the slides to give feedback and ask
 * questions.
 *
 * @author Henrik Tramberend
 * @author Sebastian Hauer (rewrite)
 */
import client from "./api-client.js";
import "../../vendor/purify.min.js"; // provides global DOMPurify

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

// Refresh the deck-wide comment list on slide change at most this often, to
// pick up questions of others without a request per slide change
const DECK_REFRESH_MS = 30000;

class Feedback {
  lang = "en";
  localization = {
    question_placeholder: "",
    answer_placeholder: "",
    interface: undefined,
    question_container: undefined,
    answer_container: undefined,
  };

  reveal = undefined;
  config = undefined;

  engine = {
    api: undefined,
    deckId: undefined,
    token: undefined,
  };

  usertoken = undefined;

  busy = false; // a send, action or login request is in flight

  // Counters of issued requests, to discard outdated responses
  menuRequest = 0;
  slideMenuRequest = 0;

  // All comments of the deck (without user specific data such as votes), for
  // the slide menu badges and the open button badge while the menu is closed
  deckComments = [];
  deckCommentsTime = 0;

  open_button = undefined;
  button_badge = undefined;

  position = undefined;

  menu = {
    container: undefined,
    badge: undefined,
    close_button: undefined,
    feedback_list: undefined,
    feedback_input: undefined,
    feedback_send_button: undefined,
    input_wrapper: undefined,
    cancel_button: undefined,
    error: undefined,
    feedback_credentials: {
      container: undefined,
      username_input: undefined,
      password_input: undefined,
      login_button: undefined,
    },
  };

  constructor(position) {
    this.position = position;
  }

  /**
   * Returns only the very basic url of the current window.
   */
  get deckURL() {
    let url = new URL(window.location);
    url.hash = "";
    url.search = "";
    url.username = "";
    url.password = "";
    return url.toString();
  }

  /**
   * Creates the engine object using the base as the URL to send messages to.
   * The deckId is a unique identifier that identifies this
   * deck and can be set in either the deck.yaml or the markdown of the deck.
   * @param {*} base A URL.
   * @param {*} deckId A unique id from deck.yaml or the deck markdown.
   */
  createEngine(base, deckId) {
    this.engine.deckId = deckId || this.deckURL;
    this.engine.api = new client(base);
    this.prepareEngine();
  }

  /**
   * Connects to the engine endpoint and fetches the usertoken and other credentials.
   * After a token was fetched, the connection is considered established and we can
   * create the interface.
   */
  async prepareEngine() {
    try {
      const token = await this.engine.api.getToken(this.engine.deckId);
      this.engine.token = token;
      const that = this; // Capture this pointer for setupInterface function call
      async function setupInterface() {
        that.createInterface();
        // The slide's list is loaded when the menu opens
        await that.requestSlideMenuUpdate();
      }
      if (this.reveal.isReady()) {
        await setupInterface();
      } else {
        this.reveal.addEventListener("ready", setupInterface);
      }
    } catch (error) {
      console.error("API function getToken() failed: ", error);
    }
  }

  get isOpen() {
    return this.menu.container.open;
  }

  /**
   * ID of the current slide. In handout mode, Reveal's current slide does
   * not change: the handout plugin reports the visible one via slideChanged.
   */
  get currentSlideId() {
    if (
      document.documentElement.classList.contains("handout") &&
      this.mostRecentSlideID
    ) {
      return this.mostRecentSlideID;
    }
    return this.reveal.getCurrentSlide()?.id;
  }

  /**
   * Opens the menu as modal dialog and updates its content.
   */
  openMenu() {
    if (this.isOpen) return;
    this.menu.container.showModal();
    this.requestMenuContent();
    this.reveal.configure({ keyboard: false });
    this.open_button.setAttribute("aria-expanded", "true");
    this.menu.close_button.focus();
  }

  /**
   * Closes the menu and cleans up immediately. The close event runs onClose()
   * again, which covers native closing (ESC).
   */
  closeMenu() {
    if (!this.isOpen) return;
    this.menu.container.close();
    this.onClose();
  }

  /**
   * Cleanup after closing, idempotent. Also the dialog's close event handler.
   */
  onClose() {
    // close event is async: skip if the dialog was reopened in the meantime
    if (this.isOpen) return;
    this.open_button.setAttribute("aria-expanded", "false");
    if (!document.documentElement.classList.contains("handout")) {
      this.reveal.configure({ keyboard: true });
    }
  }

  /**
   * Switches the login form between login (fields + sign-in button) and
   * admin mode (only the sign-out button).
   */
  setAdminMode(admin) {
    const form = this.menu.feedback_credentials;
    const label = admin
      ? this.localization.interface.logout_as_admin
      : this.localization.interface.login_as_admin;
    form.container.classList.toggle("admin", admin);
    form.username_input.value = "";
    form.password_input.value = "";
    form.login_button.classList.toggle("fa-sign-in-alt", !admin);
    form.login_button.classList.toggle("fa-sign-out-alt", admin);
    form.login_button.title = label;
    form.login_button.setAttribute("aria-label", label);
  }

  /**
   * Leaves admin mode.
   */
  logout() {
    this.engine.token.admin = null;
    this.setAdminMode(false);
    // Answers and edits of others' questions need the admin token
    if (this.isEditing) this.clearTextArea();
    this.requestMenuContent();
  }

  /**
   * Tries to perfom a login with the entered credentials.
   */
  async sendLogin() {
    const form = this.menu.feedback_credentials;
    // Not via required attributes: they would block the logout submit
    const empty = [form.username_input, form.password_input].find(
      (input) => !input.value
    );
    if (empty) {
      empty.focus();
      return;
    }
    if (this.busy) return;
    this.busy = true;
    let credentials = {
      login: form.username_input.value,
      password: form.password_input.value,
      deck: this.engine.deckId,
    };
    try {
      form.password_input.classList.remove("error");
      const token = await this.engine.api.getLogin(credentials);
      this.engine.token.admin = token.admin;
      this.setAdminMode(true);
      this.requestMenuContent();
    } catch (error) {
      console.error(error);
      form.password_input.value = "";
      form.password_input.classList.add("error");
      form.password_input.focus();
    } finally {
      this.busy = false;
    }
  }

  /**
   * Publishes a comment to the engine.
   * @param {*} event
   */
  async sendComment(event) {
    // Before any await, otherwise Shift+Enter already inserted a newline
    event.stopPropagation();
    event.preventDefault();

    const input = this.menu.feedback_input;
    // Ignore empty input and repeated sends while a request is in flight
    if (!input.value.trim() || this.busy) return;
    this.busy = true;
    this.showError();

    const slideId = this.currentSlideId;
    try {
      if (input.hasAttribute("answer")) {
        await this.engine.api.postAnswer(
          input.commentId,
          this.engine.token.admin,
          input.value,
          null
        );
      } else {
        await this.engine.api.submitComment(
          this.engine.deckId,
          slideId,
          this.engine.token.admin || this.usertoken,
          input.value,
          input.commentId,
          window.location.toString()
        );
      }
      this.clearTextArea();
      await this.requestMenuContent();
      await this.requestSlideMenuUpdate();
    } catch (error) {
      console.error(error);
      this.showError(this.localization.send_error);
    } finally {
      this.busy = false;
    }
  }

  /**
   * Shows an error message above the text area (announced by screen
   * readers), or hides it if message is empty.
   */
  showError(message = "") {
    this.menu.error.textContent = message;
  }

  /**
   * Sets the text area mode: a new question (no comment), editing the
   * question comment, or answering it.
   */
  setInputMode({ comment = null, answer = false, value = "" } = {}) {
    const input = this.menu.feedback_input;
    input.value = value;
    input.commentId = comment?.id ?? null;
    input.toggleAttribute("answer", answer);
    input.placeholder = answer
      ? this.localization.answer_placeholder
      : this.localization.question_placeholder;
    input.ariaLabel = answer
      ? this.localization.answer_container.answer
      : this.localization.question_container.question;
    this.showError();
    this.menu.input_wrapper.classList.toggle("editing", comment != null);
  }

  /**
   * True while editing or answering an existing comment.
   */
  get isEditing() {
    return this.menu.feedback_input.commentId != null;
  }

  /**
   * Clears the text area and resets its state.
   */
  clearTextArea() {
    this.setInputMode();
  }

  /**
   * Cancels editing or answering, if active.
   */
  cancelEdit() {
    if (!this.isEditing) return;
    this.clearTextArea();
    this.menu.feedback_input.focus();
  }

  /**
   * Updates the badges of the open-button and the menu header.
   * @param {*} value
   * @param {*} answered
   */
  updateBadges(value, answered) {
    let label;
    if (value > 0) {
      label = `${this.localization.interface.open_label}, ${value} ${this.localization.interface.question_string}`;
    } else {
      label = this.localization.interface.open_label;
    }
    this.button_badge.textContent = value;
    this.button_badge.setAttribute("data-count", value);
    this.open_button.title = label;
    this.open_button.ariaLabel = label;
    this.menu.badge.textContent = value;
    this.menu.badge.setAttribute("data-count", value);
    if (answered) {
      this.button_badge.classList.add("answered");
      this.menu.badge.classList.add("answered");
    } else {
      this.button_badge.classList.remove("answered");
      this.menu.badge.classList.remove("answered");
    }
  }

  /**
   * Simply removes all visible questions (from the UI, not the engine)
   */
  clearQuestionList() {
    while (this.menu.feedback_list.firstChild) {
      this.menu.feedback_list.removeChild(this.menu.feedback_list.lastChild);
    }
  }

  /**
   * Requests the questions of the current slide (with the user's votes) and
   * shows them in the menu.
   * @returns A promise that resolves when the update is finished
   */
  async requestMenuContent() {
    const slideId = this.currentSlideId;
    if (!slideId) {
      console.error("Can not determine the current slide.");
      return;
    }
    const request = ++this.menuRequest;
    try {
      const token = this.engine.token.admin || this.usertoken;
      const deckId = this.engine.deckId;
      const list = await this.engine.api.getComments(deckId, slideId, token);
      // Responses may arrive out of order: only apply the latest request
      if (request !== this.menuRequest) return;
      this.updateMenuContent(list);
    } catch (error) {
      console.error(error);
    }
  }

  /**
   * Prepares the text area to answer a question.
   * @param {*} comment
   */
  answerQuestion(comment) {
    this.setInputMode({ comment, answer: true });
    this.menu.feedback_input.focus();
  }

  /**
   * Prepares the text area to edit a question.
   * @param {*} comment
   */
  editQuestion(comment) {
    this.setInputMode({ comment, value: comment.markdown });
    this.menu.feedback_input.focus();
  }

  /**
   * Runs a list action (vote, delete, mark), one at a time: clicks while a
   * request is in flight are ignored. Shows an error if it fails, and
   * re-renders the list either way (a failed action may be partially done).
   */
  async runAction(action, { refreshSlideMenu = true } = {}) {
    if (this.busy) return;
    this.busy = true;
    this.showError();
    try {
      await action();
    } catch (error) {
      console.error(error);
      this.showError(this.localization.action_error);
    } finally {
      this.busy = false;
    }
    await this.requestMenuContent();
    if (refreshSlideMenu) await this.requestSlideMenuUpdate();
  }

  /**
   * Deletes the passed comment, after confirmation.
   * @param {*} comment
   */
  deleteQuestion(comment) {
    if (!confirm(this.localization.question_container.confirm_delete)) return;
    return this.runAction(async () => {
      const token = this.engine.token.admin || this.usertoken;
      await this.engine.api.deleteComment(comment.id, token);
      if (this.menu.feedback_input.commentId === comment.id) {
        this.clearTextArea();
      }
    });
  }

  /**
   * Deletes all answers to a comment, after confirmation. Stops at the first
   * failure.
   * @param {*} comment
   */
  resetAnswers(comment) {
    if (!confirm(this.localization.question_container.confirm_reset)) return;
    return this.runAction(async () => {
      for (const answer of comment.answers) {
        await this.engine.api.deleteAnswer(answer.id, this.engine.token.admin);
      }
    });
  }

  /**
   * Deletes the passed answer, after confirmation.
   * @param {*} answer
   */
  deleteAnswer(answer) {
    if (!confirm(this.localization.answer_container.confirm_delete)) return;
    return this.runAction(() =>
      this.engine.api.deleteAnswer(answer.id, this.engine.token.admin)
    );
  }

  /**
   * Marks a question as answered (does not need to have a written answer)
   * @param {*} comment
   */
  markQuestion(comment) {
    return this.runAction(() =>
      this.engine.api.postAnswer(comment.id, this.engine.token.admin)
    );
  }

  /**
   * Gives the comment a +1 or revokes it if this user has already done so.
   * @param {*} comment
   */
  voteComment(comment) {
    const vote = { comment: comment.id, voter: this.usertoken };
    return this.runAction(() => this.engine.api.voteComment(vote), {
      refreshSlideMenu: false,
    });
  }

  /**
   * Creates a question list item that represents a question.
   * @param {*} comment
   * @returns
   */
  createQuestionContainer(comment) {
    let text = this.localization.question_container;

    let isAdmin = this.engine.token.admin != null;
    let isAuthor = comment.author === this.usertoken;
    let isDeletable = isAdmin || (isAuthor && comment.answers.length == 0);
    let isAnswered = comment.answers && comment.answers.length > 0;

    let template = document.createElement("template");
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
        isAdmin
          ? `<button class="fa fa-reply feedback-answer-question-button" title="${text.add}" aria-label="${text.add}"></button>`
          : ""
      }
      ${
        isAnswered
          ? `<button class="far fa-check-circle answered feedback-reset-answers-button" title="${
              isAdmin ? text.reset : text.answered
            }" aria-label="${isAdmin ? text.reset : text.answered}" aria-disabled="${!isAdmin}"></button>`
          : `<button class="far fa-circle notanswered feedback-mark-answered-button" title="${
              isAdmin ? text.mark : text.notanswered
            }" aria-label="${isAdmin ? text.mark : text.notanswered}" aria-disabled="${!isAdmin}"></button>`
      }
    </div>
  </div>
</li>`;
    let question = template.content.firstElementChild;
    if (!isAuthor) {
      let voteButton = question.querySelector(".vote");
      voteButton.addEventListener("click", (event) =>
        this.voteComment(comment)
      );
    }
    if (isDeletable) {
      let editButton = question.querySelector(".feedback-edit-question-button");
      editButton.addEventListener("click", (event) =>
        this.editQuestion(comment)
      );
      let deleteButton = question.querySelector(
        ".feedback-delete-question-button"
      );
      deleteButton.addEventListener("click", (event) =>
        this.deleteQuestion(comment)
      );
    }
    // Marking needs the admin token, for others it only shows the state
    if (isAdmin) {
      if (isAnswered) {
        question
          .querySelector(".feedback-reset-answers-button")
          .addEventListener("click", () => this.resetAnswers(comment));
      } else {
        question
          .querySelector(".feedback-mark-answered-button")
          .addEventListener("click", () => this.markQuestion(comment));
      }
      let addButton = question.querySelector(
        ".feedback-answer-question-button"
      );
      addButton.addEventListener("click", (event) =>
        this.answerQuestion(comment)
      );
    }
    return question;
  }

  /**
   * Creates a question list item that represents an answer.
   * @param {*} answer
   * @returns
   */
  createAnswerContainer(answer) {
    let isAdmin = this.engine.token.admin != null;
    let text = this.localization.answer_container;
    let url = answer.link ? safeLink(answer.link) : undefined;
    let html = sanitize(answer.html);
    let template = document.createElement("template");
    template.innerHTML = String.raw`
      <li class="feedback-item answer" data-key="a${answer.id}">
        <div class="feedback-content">
          <span class="sr-only">${text.answer}: </span>${html}
        </div>
        <div class="feedback-controls">
          ${
            isAdmin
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
    let item = template.content.cloneNode(true);
    if (isAdmin) {
      let deleteButton = item.querySelector(".feedback-delete-answer-button");
      deleteButton.addEventListener("click", () => this.deleteAnswer(answer));
    }
    return item;
  }

  /**
   * Updates the question menu content with the question list.
   * @param {*} list
   */
  updateMenuContent(list) {
    let allAnswered = true;
    for (let comment of list) {
      const isAnswered = comment.answers && comment.answers.length > 0;
      if (!isAnswered) {
        allAnswered = false;
        break;
      }
    }

    this.updateBadges(list.length, allAnswered);

    const focus = this.saveListFocus();
    const scrollTop = this.menu.feedback_list.scrollTop;
    this.clearQuestionList();

    // re-fill question container
    for (let comment of list) {
      let item = this.createQuestionContainer(comment);
      this.menu.feedback_list.appendChild(item);
      for (let answer of comment.answers) {
        let block = this.createAnswerContainer(answer);
        this.menu.feedback_list.appendChild(block);
      }
    }
    if (this.menu.feedback_list.firstElementChild) {
      this.menu.feedback_list.firstElementChild.setAttribute("tabindex", "0");
    }
    const buttons = this.menu.feedback_list.querySelectorAll("button");
    for (const button of buttons) {
      button.setAttribute("tabindex", "-1");
    }
    window.MathJax?.typeset?.([this.menu.feedback_list]);
    // Keep the position when re-rendering after an action in the list
    this.menu.feedback_list.scrollTop = focus ? scrollTop : 0;
    this.restoreListFocus(focus);
  }

  /**
   * Remembers which list item (and which of its buttons) has focus, since
   * re-rendering the list would drop it.
   */
  saveListFocus() {
    const list = this.menu.feedback_list;
    const item = document.activeElement?.closest("li");
    if (!item || !list.contains(item)) return null;
    const buttons = [...item.querySelectorAll(".feedback-controls button")];
    return {
      key: item.dataset.key,
      index: [...list.children].indexOf(item),
      button: buttons.indexOf(document.activeElement),
    };
  }

  /**
   * Focuses the remembered item and button again. If the item is gone
   * (deleted), focuses the item now at its position, or the text area if
   * the list is empty.
   */
  restoreListFocus(saved) {
    if (!saved) return;
    const list = this.menu.feedback_list;
    const items = [...list.children];
    let item = items.find((i) => i.dataset.key === saved.key);
    let button;
    if (item) {
      button = item.querySelectorAll(".feedback-controls button")[saved.button];
    } else {
      item = items[Math.min(saved.index, items.length - 1)];
    }
    if (!item) {
      this.menu.feedback_input.focus();
      return;
    }
    // roving tabindex: only the focused item is tabbable
    for (const i of items) i.removeAttribute("tabindex");
    item.setAttribute("tabindex", "0");
    if (button) this.enterControls(item, button);
    else item.focus();
  }

  /**
   * Makes the item's buttons tabbable and focuses one of them (the first by
   * default). They become untabbable again when focus leaves them.
   */
  enterControls(item, button) {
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
   * Initializes the value of the token_input field based on stored values or
   * a random value if none stored was found.
   */
  initializeUsertoken() {
    let localToken = window.localStorage.getItem("feedback-user-token");
    if (this.engine && this.engine.token && this.engine.token.authorized) {
      // If you are logged in externally
      this.usertoken = this.engine.token.authorized;
      this.menu.container.classList.add("authorized");
    } else if (localToken) {
      // If you already have a token in localstorage
      this.usertoken = localToken;
    } else {
      // If you have none of that, take a random token and save it to localstorage
      this.usertoken = this.engine.token.random;
      window.localStorage.setItem("feedback-user-token", this.usertoken);
    }
  }

  /**
   * Requests the api to send a list of questions to update the main slide menu.
   * @returns Promise that resolves when the update is finished
   */
  async requestSlideMenuUpdate() {
    const request = ++this.slideMenuRequest;
    this.deckCommentsTime = Date.now();
    try {
      const list = await this.engine.api.getComments(this.engine.deckId);
      // Responses may arrive out of order: only apply the latest request
      if (request !== this.slideMenuRequest) return;
      this.deckComments = list;
      this.updateSlideMenu(list);
      // The handout shows all questions below their slides
      const handout = this.reveal.getPlugin("handout");
      if (handout?.isActive?.()) handout.updateFeedback?.(list);
      // While open, the menu's own list keeps the badges up to date
      if (!this.isOpen) this.updateBadgesFromDeck();
    } catch (error) {
      console.error(error);
    }
  }

  /**
   * Updates the badges for the current slide from the deck-wide list.
   */
  updateBadgesFromDeck() {
    const slideId = this.currentSlideId;
    const list = this.deckComments.filter((c) => c.slide === slideId);
    this.updateBadges(
      list.length,
      list.every((c) => c.answers?.length > 0)
    );
  }

  /**
   * Counts the questions for each slide and adds a badge in the slide menu.
   * Now talks to the slide menu via its plugin instead of using querySelectors.
   * @param {*} list
   */
  updateSlideMenu(list) {
    let menu_plugin = this.reveal.getPlugin("decker-menu");
    // The menu plugin may be disabled or not built (print mode)
    if (!menu_plugin?.getSlideList) return;
    let slide_list = menu_plugin.getSlideList();
    for (let item of slide_list) {
      item.removeAttribute("data-questions");
      item.removeAttribute("data-answered");
    }
    for (let comment of list) {
      const slideID = comment.slide;
      const slide = document.getElementById(slideID);
      if (slide) {
        let item = menu_plugin.getListItemByID(slideID);
        if (item) {
          let questions = item.hasAttribute("data-questions")
            ? parseInt(item.getAttribute("data-questions"))
            : 0;
          let answered = item.hasAttribute("data-answered")
            ? item.getAttribute("data-answered") === "true"
            : true;

          questions = questions + 1;
          answered = answered && comment.answers.length > 0;

          item.setAttribute("data-questions", questions);
          item.setAttribute("data-answered", answered);
        }
      } else {
        //Major error: Slide not found
        console.warn("Could not find slide with ID: " + slideID);
      }
    }
  }

  /**
   * Sets up the whole interface: Button and the right hidden question menu.
   */
  createInterface() {
    let text = this.localization.interface;
    let button_string = String.raw`<button class="fa-button open-button" title="${text.open_label}" aria-label="${text.open_label}" aria-controls="feedback-menu" aria-haspopup="dialog" aria-expanded="false">
      <span class="feedback-button"></span>
      <div class="feedback-badge"></div>
    </button>`;

    let menu_string = String.raw`<dialog id="feedback-menu" class="feedback-menu" aria-labelledby="feedback-title">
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
          <textarea aria-describedby="feedback-error" placeholder="${this.localization.question_placeholder}" aria-label="${this.localization.question_container.question}"></textarea>
          <button class="fa-button fas fa-times feedback-cancel-button" title="${text.cancel_edit}" aria-label="${text.cancel_edit}"></button>
        </div>
        <button class="feedback-send-button" aria-label="${this.localization.send_comment_label}"><span class="fas fa-paper-plane"></span><span>${this.localization.send_comment_html}</span></button>
      </div>
      <div class="feedback-footer">
        <form class="feedback-credentials">
          <input id="feedback-username" name="username" autocomplete="username" placeholder="${text.username_placeholder}" aria-label="${text.username_placeholder}">
          <input id="feedback-password" name="password" autocomplete="current-password" placeholder="${text.password_placeholder}" aria-label="${text.password_placeholder}" type="password">
          <button id="feedback-login-send" type="submit" class="fa-button fas fa-sign-in-alt" title="${text.login_as_admin}" aria-label="${text.login_as_admin}"></button>
        </form>
      </div>
    </dialog>`;

    let button_template = document.createElement("template");
    let menu_template = document.createElement("template");
    button_template.innerHTML = button_string;
    menu_template.innerHTML = menu_string;
    let button = button_template.content.firstChild;
    let menu = menu_template.content.firstChild;

    /* Setup references */

    this.open_button = button;
    this.menu.container = menu;

    this.button_badge = button.querySelector(".feedback-badge");

    this.menu.feedback_input = menu.querySelector(
      ".feedback-question-input textarea"
    );
    this.menu.feedback_send_button = menu.querySelector(
      ".feedback-send-button"
    );
    this.menu.input_wrapper = menu.querySelector(".feedback-input-wrapper");
    this.menu.cancel_button = menu.querySelector(".feedback-cancel-button");
    this.menu.error = menu.querySelector(".feedback-error");
    this.menu.badge = menu.querySelector(".counter");
    this.menu.feedback_list = menu.querySelector(".feedback-list");
    this.menu.close_button = menu.querySelector(".feedback-close");
    this.menu.feedback_credentials.container = menu.querySelector(
      ".feedback-credentials"
    );
    this.menu.feedback_credentials.username_input =
      menu.querySelector("#feedback-username");
    this.menu.feedback_credentials.password_input =
      menu.querySelector("#feedback-password");
    this.menu.feedback_credentials.login_button = menu.querySelector(
      "#feedback-login-send"
    );

    /* Add EventListeners */

    this.open_button.addEventListener("click", () => this.openMenu());

    this.menu.feedback_send_button.addEventListener("click", (event) =>
      this.sendComment(event)
    );
    this.menu.close_button.addEventListener("click", () => this.closeMenu());
    this.menu.cancel_button.addEventListener("click", () => this.cancelEdit());
    this.menu.feedback_input.addEventListener("input", () => this.showError());
    this.menu.feedback_input.addEventListener("keydown", (event) => {
      if (event.key === "Enter" && event.shiftKey) {
        this.sendComment(event);
      }
      // Esc cancels editing/answering first, closes the dialog otherwise
      if (event.key === "Escape" && this.isEditing) {
        event.preventDefault();
        event.stopPropagation();
        this.cancelEdit();
      }
    });

    this.menu.feedback_credentials.password_input.addEventListener(
      "input",
      () => this.menu.feedback_credentials.password_input.classList.remove("error")
    );

    // Enter in either field or the button submits the form: login, or
    // logout in admin mode (then only the button is shown)
    this.menu.feedback_credentials.container.addEventListener(
      "submit",
      (event) => {
        event.preventDefault();
        if (this.engine.token.admin) this.logout();
        else this.sendLogin();
      }
    );

    this.slideChanged = (slide) => {
      this.mostRecentSlideID = slide?.id;
      // An edit or answer belongs to a question of the previous slide
      if (this.isEditing) this.clearTextArea();
      if (this.isOpen) {
        this.requestMenuContent();
      } else {
        // No request while closed: badges from the deck-wide list, and the
        // previous slide's questions must not show up when opening
        this.clearQuestionList();
        this.updateBadgesFromDeck();
      }
      if (Date.now() - this.deckCommentsTime > DECK_REFRESH_MS) {
        this.requestSlideMenuUpdate();
      }
    };
    this.reveal.addEventListener("slidechanged", (event) => {
      this.slideChanged(event.currentSlide);
    });

    /* Trap focus inside Menu */

    this.menu.feedback_credentials.login_button.addEventListener(
      "keydown",
      (event) => {
        if (event.key === "Tab" && !event.shiftKey) {
          event.preventDefault();
          this.menu.close_button.focus();
        }
      }
    );

    this.menu.feedback_list.addEventListener("keydown", (event) => {
      function changeFocus(element) {
        if (document.activeElement && document.activeElement.tagName === "LI") {
          document.activeElement.removeAttribute("tabindex");
        }
        element.setAttribute("tabindex", "0");
        element.focus();
      }
      const firstItem = this.menu.feedback_list.firstElementChild;
      const lastItem = this.menu.feedback_list.lastElementChild;
      if (event.key === "ArrowDown") {
        if (document.activeElement && document.activeElement.tagName === "LI") {
          if (document.activeElement === lastItem) {
            changeFocus(firstItem);
          } else {
            const target = document.activeElement.nextElementSibling;
            changeFocus(target);
          }
        }
      }
      if (event.key === "ArrowUp") {
        if (document.activeElement && document.activeElement.tagName === "LI") {
          if (document.activeElement === firstItem) {
            changeFocus(lastItem);
          } else {
            const target = document.activeElement.previousElementSibling;
            changeFocus(target);
          }
        }
      }
      if (event.key === "Enter") {
        if (document.activeElement && document.activeElement.tagName === "LI") {
          if (this.enterControls(document.activeElement)) {
            event.preventDefault();
          }
        }
      }
      if (event.key === "Escape") {
        if (
          document.activeElement &&
          document.activeElement.tagName === "BUTTON"
        ) {
          const listElement = document.activeElement.closest("li");
          listElement.focus();
          event.preventDefault();
          event.stopPropagation();
        }
      }
      if (event.key === "Tab") {
        // If we have focus on one of the buttons
        if (
          document.activeElement &&
          document.activeElement.tagName === "BUTTON"
        ) {
          const controls = document.activeElement.closest(".feedback-controls");
          const buttons = controls.querySelectorAll("button");
          const firstButton = buttons[0];
          const lastButton = buttons[buttons.length - 1];
          if (document.activeElement === lastButton && !event.shiftKey) {
            firstButton.focus();
            event.preventDefault();
            event.stopPropagation();
          }
          if (document.activeElement === firstButton && event.shiftKey) {
            lastButton.focus();
            event.preventDefault();
            event.stopPropagation();
          }
        }
      }
    });

    this.menu.close_button.addEventListener("keydown", (event) => {
      if (event.key === "Tab" && event.shiftKey) {
        event.preventDefault();
        this.menu.feedback_credentials.login_button.focus();
      }
    });

    /* Cleanup on every close, including native ESC */

    this.menu.container.addEventListener("close", () => this.onClose());

    /* Close on click on the backdrop (reported as click on the dialog itself) */

    this.menu.container.addEventListener("click", (event) => {
      if (event.target !== this.menu.container) return;
      const r = this.menu.container.getBoundingClientRect();
      const inside =
        event.clientX >= r.left &&
        event.clientX <= r.right &&
        event.clientY >= r.top &&
        event.clientY <= r.bottom;
      if (!inside) this.closeMenu();
    });

    /* Place Button in UI */

    if (this.reveal.hasPlugin("ui-anchors")) {
      let anchors = this.reveal.getPlugin("ui-anchors");
      anchors.placeButton(this.open_button, this.position);
    }
    document.body.prepend(this.menu.container);

    /* Finish setup before presentation */

    this.initializeUsertoken();
  }
}

const printMode = /print-pdf/i.test(window.location.search);

let plugin = () => {
  return {
    id: "feedback",

    slideChanged: () => {
      /* will be redefined below */
    },

    init(reveal) {
      if (printMode) return;
      const instance = new Feedback("TOP_RIGHT");
      instance.reveal = reveal;
      instance.config = reveal.getConfig().feedback;
      instance.lang = Decker.uiLanguage();

      //TODO Get this from external sources

      instance.localization = {
        question_placeholder:
          "Type question, ⇧⏎ (Shift-Return) to enter. Use Markdown for formatting.",
        answer_placeholder:
          "Type answer, ⇧⏎ (Shift-Return) to enter. Use Markdown for formatting.",
        send_comment_label: "Send Message",
        send_comment_html: "Send<br>Message",
        send_error: "Your message could not be sent. Please try again.",
        action_error: "The action failed. Please try again.",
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
      };

      if (instance.lang === "de") {
        instance.localization = {
          question_placeholder:
            "Frage hier eingeben und mit ⇧⏎ (Umschalt-Eingabe) absenden. Markdown kann zur Formatierung genutzt werden.",
          answer_placeholder:
            "Antwort hier eingeben und mit ⇧⏎ (Umschalt-Eingabe) absenden. Markdown kann zur Formatierung genutzt werden.",
          send_comment_label: "Nachricht senden",
          send_comment_html: "Nachricht<br>senden",
          send_error:
            "Die Nachricht konnte nicht gesendet werden. Bitte erneut versuchen.",
          action_error:
            "Die Aktion ist fehlgeschlagen. Bitte erneut versuchen.",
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
        };
      }

      // slideChanged has to triggered from handout plugin
      this.slideChanged = (slide) => instance.slideChanged?.(slide);
      this.getEngine = () => instance.engine;

      let url = instance.config?.server || instance.config?.["base-url"];
      let id = instance.config?.deckID || instance.config?.["deck-id"];
      if (url) instance.createEngine(url, id);
    },
  };
};

export default plugin;
