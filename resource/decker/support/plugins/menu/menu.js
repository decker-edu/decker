/**
 * A rewrite of the Slide Menu, inspired by the Reveal.js Slide Menu Plugin
 * made by Greg Denehy but leaving out a lot of configuration options and adding
 * accessibility features. The menu is a native modal <dialog>, which makes the
 * rest of the page inert, keeps focus inside, closes on ESC and restores focus.
 *
 * @author Sebastian Hauer
 */

// import functionality for light/dark mode
import * as colorScheme from "../../js/color-scheme.js";

class SlideMenu {
  reveal;
  open_button;
  position;
  menu;

  constructor(position, reveal) {
    this.reveal = reveal;
    this.open_button = undefined;
    this.menu = {
      container: undefined,
      header: undefined,
      home_button: undefined,
      search_button: undefined,
      print_button: undefined,
      color_button: undefined,
      close_button: undefined,
      fullscreen_button: undefined,
      slide_list: undefined
    };
    this.position = position;
    this.localization = undefined;
  }

  get isOpen() {
    return this.menu.container.open;
  }

  getListItemByID(slideid) {
    let childNodes = this.menu.slide_list.childNodes;
    for (const child of childNodes) {
      if (child.getAttribute("data-slide-id") === slideid) {
        return child;
      }
    }
    return undefined;
  }

  /**
   * Exposes the slide list for other plugins.
   * @returns
   */
  getSlideList() {
    return this.menu.slide_list.childNodes;
  }

  /**
   * Opens or closes the menu.
   */
  toggleMenu() {
    if (this.isOpen) {
      this.closeMenu();
    } else {
      this.openMenu();
    }
  }

  /**
   * Opens the menu as modal dialog.
   */
  openMenu() {
    if (this.isOpen) return;
    this.menu.container.showModal();
    this.disableKeybinds();
    this.open_button.setAttribute("aria-expanded", "true");
    this.menu.close_button.setAttribute("tabindex", "0");
    this.menu.close_button.focus();
    this.menu.slide_list.querySelector("[aria-current]")?.scrollIntoView({
      block: "center",
      behavior: "instant",
      container: "nearest"
    });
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
    for (const button of this.menu.header.querySelectorAll("button")) {
      button.setAttribute("tabindex", "-1");
    }
    this.open_button.setAttribute("aria-expanded", "false");
    this.enableKeybinds();
  }

  /**
   * Navigate to index page
   */
  goToIndex() {
    let projectPath = Decker.meta.projectPath;
    if (projectPath.endsWith("/")) {
      window.location = projectPath + "index.html";
    } else {
      window.location = projectPath + "/index.html";
    }
  }

  /**
   * Toggles the searchbar of the searchbar plugin.
   */
  toggleSearchbar() {
    if (this.reveal.hasPlugin("search"))
      this.reveal.getPlugin("search").toggle();
  }

  /**
   * Reopens the tab with ?print-pdf to allow PDF printing.
   */
  printPDF() {
    if (confirm(this.localization.print_confirmation)) {
      let url =
        location.protocol +
        "//" +
        location.host +
        location.pathname +
        "?print-pdf";
      window.open(url, "_self");
    }
  }

  disableKeybinds() {
    this.reveal.configure({ keyboard: false });
  }

  enableKeybinds() {
    // Do not enable keybinds again when we leaving in handout mode
    if (!document.documentElement.classList.contains("handout")) {
      this.reveal.configure({ keyboard: true });
    }
  }

  /**
   * Keyboard navigation in the slide list (roving tabindex): Up/Down move
   * with wrap-around, Home/End jump to the first/last slide.
   * @param {*} event The Keyboard Event
   */
  traverseList(event) {
    const current = document.activeElement;
    if (!this.isOpen || !current?.classList.contains("slide-link")) return;
    const list = this.menu.slide_list;
    const item = current.parentElement;
    let targetItem;
    switch (event.key) {
      case "ArrowUp":
        targetItem = item.previousElementSibling ?? list.lastElementChild;
        break;
      case "ArrowDown":
        targetItem = item.nextElementSibling ?? list.firstElementChild;
        break;
      case "Home":
        targetItem = list.firstElementChild;
        break;
      case "End":
        targetItem = list.lastElementChild;
        break;
      default:
        return;
    }
    const target = targetItem.firstElementChild;
    current.setAttribute("tabindex", "-1");
    target.setAttribute("tabindex", "0");
    target.focus();
    event.preventDefault();
  }

  /**
   * Keyboard navigation in the button toolbar (roving tabindex): arrow keys
   * move with wrap-around.
   * @param {*} event The Keyboard Event
   */
  traverseButtons(event) {
    const current = document.activeElement;
    if (!current || current.parentElement !== this.menu.header) return;
    let target;
    switch (event.key) {
      case "ArrowLeft":
      case "ArrowUp":
        target =
          current.previousElementSibling ?? this.menu.header.lastElementChild;
        break;
      case "ArrowRight":
      case "ArrowDown":
        target =
          current.nextElementSibling ?? this.menu.header.firstElementChild;
        break;
      default:
        return;
    }
    current.setAttribute("tabindex", "-1");
    target.setAttribute("tabindex", "0");
    target.focus();
    event.preventDefault();
  }

  /**
   * Instantiates the ui button that opens the menu.
   */
  initializeButton() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<button id="decker-menu-button" class="fa-button fas fa-bars" title="${this.localization.open_button_label}" aria-label="${this.localization.open_button_label}" aria-haspopup="dialog" aria-expanded="false" aria-controls="decker-menu">
    </button>`;

    let button = template.content.firstElementChild;
    button.addEventListener("click", () => this.toggleMenu());
    this.open_button = button;
  }

  /**
   * Instantiates the menu.
   */
  initializeSlideList() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<ul class="slide-list" aria-label="${this.localization.navigation_list_label}"></ul>`;
    let list = template.content.firstElementChild;
    let slides = document.querySelectorAll(".slides > section");
    slides.forEach((slide, h) => {
      let subslides = slide.querySelectorAll("section");
      if (subslides.length > 0) {
        subslides.forEach((subslide, v) => {
          list.appendChild(this.createListItem(subslide, h, v));
        });
      } else {
        list.appendChild(this.createListItem(slide, h, undefined));
      }
    });
    this.menu.container.appendChild(list);
    this.menu.slide_list = list;
  }

  /**
   * A separator slide has class .section or a single h1 as its only content.
   * @param {*} slide
   * @returns
   */
  isSectionSlide(slide) {
    const h1 = slide.querySelector("h1");
    return (
      slide.classList.contains("section") ||
      (!!h1 && h1.parentElement.children.length === 1)
    );
  }

  /**
   * Creates a single list item for the slide list.
   * @param {*} slide
   * @param {*} h
   * @param {*} v
   * @returns
   */
  createListItem(slide, h, v) {
    let title = this.getTitle(slide, "h1, h2, h3, h4, h5");
    title = `${h + 1}.${v !== undefined ? v + 1 : ""} ${title}`;

    // Build via DOM API: titles are plain text and must not be parsed as HTML.
    let item = document.createElement("li");
    item.className = "slide-list-item";
    if (this.isSectionSlide(slide)) item.classList.add("separator-slide");
    item.dataset.slideH = h;
    if (v !== undefined) item.dataset.slideV = v;
    item.dataset.slideId = slide.id;

    let link = document.createElement("a");
    link.className = "slide-link";
    link.href = "#" + slide.id;
    link.target = "_self";
    link.textContent = title;
    link.addEventListener("click", () => this.closeMenu());
    item.appendChild(link);
    return item;
  }

  /**
   * Tries to retrieve the title of a slide by various means.
   * @param {*} section
   * @param {*} selector
   * @returns
   */
  getTitle(section, selector) {
    let title = this.getTitleFromAttributesOrChildren(section, selector);
    if (!title) {
      title = this.getTitleFromSectionContent(section);
    }
    title = title?.replace(/\s+/g, " ").trim();
    return title || this.localization.no_title;
  }

  /**
   * Taken from Greg Denehy's Menu Plugin. Tries to find a title by going through
   * data-menu-title attribute of the given section, finding any element with the
   * class .menu-title or checking if there is an element with the custom selector
   * in the slide. If there is none, returns undefined.
   * @param {*} section
   * @param {*} selector
   * @returns The title of a slide or undefined.
   */
  getTitleFromAttributesOrChildren(section, selector) {
    let title =
      section.getAttribute("data-menu-title") ||
      section.getAttribute("menu-title");
    if (!title) {
      let element = section.querySelector(".menu-title");
      if (element) {
        title = element.textContent;
      }
    }
    if (!title && selector) {
      let element = section.querySelector(selector);
      if (element) {
        title = element.textContent;
      }
    }
    return title;
  }

  /**
   * Taken from Greg Denehy's Menu Plugin.
   * Searches the content of a slide for any text and uses that as a title.
   * @param {*} section
   * @returns
   */
  getTitleFromSectionContent(section) {
    // Collect visible text only: skip speaker notes, scripts and math source.
    const skip = "aside.notes, script, style, .math, mjx-container";
    const walker = document.createTreeWalker(section, NodeFilter.SHOW_TEXT, {
      acceptNode: (node) =>
        node.parentElement?.closest(skip)
          ? NodeFilter.FILTER_REJECT
          : NodeFilter.FILTER_ACCEPT
    });
    const parts = [];
    while (walker.nextNode()) parts.push(walker.currentNode.nodeValue);
    const text = parts.join(" ").replace(/\s+/g, " ").trim();
    if (!text) return undefined;
    // limit to 16 chars plus any consecutive non-whitespace chars (to avoid breaking words)
    const short = text.replace(/^(.{16}\S*).*/, "$1");
    return short.length < text.length ? short + "..." : short;
  }

  /**
   * Instantiates the whole menu and adds it to the DOM.
   */
  initializeMenu() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<dialog class="decker-menu" id="decker-menu" aria-label="${this.localization.navigationmenu_label}">
      <div class="menu-header" role="toolbar">
        <button id="decker-menu-close-button" class="fa-button fas fa-times-circle" title="${this.localization.close_label}" aria-label="${this.localization.close_label}" tabindex="-1">
        </button> 
        <button id="decker-menu-index-button" class="fa-button fas fa-home" title="${this.localization.home_button_label}" aria-label="${this.localization.home_button_label}" tabindex="-1">
        </button>
        <button id="decker-menu-search-button" class="fa-button fas fa-search" title="${this.localization.search_button_label}" aria-label="${this.localization.search_button_label}" tabindex="-1">
        </button>
        <button id="decker-menu-color-button" class="fa-button fas" title="${this.localization.toggle_colors_label}" aria-label="${this.localization.toggle_colors_label}" tabindex="-1">
        </button>
        <button id="decker-menu-fullscreen-button" class="fa-button fas fa-up-right-and-down-left-from-center" title="${this.localization.toggle_fullscreen_label}" aria-label="${this.localization.toggle_fullscreen_label}" tabindex="-1">
        </button>
        <button id="decker-menu-print-button" class="fa-button fas fa-print" title="${this.localization.print_pdf_label}" aria-label="${this.localization.print_pdf_label}" tabindex="-1">
        </button>
      </div>
    </dialog>`;
    let container = template.content.firstElementChild;
    this.menu.container = container;

    this.menu.header = container.querySelector(".menu-header");

    /* Getting references */
    this.menu.close_button = container.querySelector(
      "#decker-menu-close-button"
    );
    this.menu.home_button = container.querySelector(
      "#decker-menu-index-button"
    );
    this.menu.search_button = container.querySelector(
      "#decker-menu-search-button"
    );
    this.menu.print_button = container.querySelector(
      "#decker-menu-print-button"
    );
    this.menu.color_button = container.querySelector(
      "#decker-menu-color-button"
    );
    this.menu.fullscreen_button = container.querySelector(
      "#decker-menu-fullscreen-button"
    );

    /* Attach callbacks */
    this.menu.home_button.addEventListener("click", () => {
      if (this.menu.home_button.ariaDisabled === "true") return;
      this.goToIndex();
    });
    this.menu.search_button.addEventListener("click", () => {
      if (this.menu.search_button.ariaDisabled === "true") return;
      this.closeMenu();
      this.toggleSearchbar();
    });
    this.menu.print_button.addEventListener("click", () => {
      if (this.menu.print_button.ariaDisabled === "true") return;
      this.printPDF();
      this.closeMenu();
    });
    this.menu.color_button.addEventListener("click", (event) => {
      if (this.menu.color_button.ariaDisabled === "true") return;
      colorScheme.toggleColor();
    });
    if (document.fullscreenEnabled) {
      this.menu.fullscreen_button.addEventListener("click", () => {
        const request = document.fullscreenElement
          ? document.exitFullscreen()
          : document.documentElement.requestFullscreen();
        request.catch((error) => console.warn("fullscreen:", error));
      });
      // Sync icon with actual state, also when fullscreen is left via ESC
      document.addEventListener("fullscreenchange", () => {
        const full = !!document.fullscreenElement;
        const button = this.menu.fullscreen_button;
        button.classList.toggle("fa-down-left-and-up-right-to-center", full);
        button.classList.toggle("fa-up-right-and-down-left-from-center", !full);
        // The fullscreen element enters the top layer above the open dialog:
        // reopen the dialog to bring it back on top.
        if (full && this.isOpen) {
          this.closeMenu();
          this.openMenu();
        }
      });
    } else {
      // e.g. iPhone Safari: no Fullscreen API
      this.menu.fullscreen_button.ariaDisabled = "true";
    }
    this.menu.close_button.addEventListener("click", () => this.closeMenu());

    if (window.Decker.isElectron())
      this.menu.print_button.ariaDisabled = "true";

    if (!window.Decker?.meta?.projectPath)
      this.menu.home_button.ariaDisabled = "true";

    if (!this.reveal.hasPlugin("search"))
      this.menu.search_button.ariaDisabled = "true";

    const colorSetting = window.Decker?.meta?.colorscheme;
    if (colorSetting == "light" || colorSetting == "dark")
      this.menu.color_button.ariaDisabled = "true";

    this.initializeSlideList();
    this.menu.slide_list.addEventListener("keydown", (event) =>
      this.traverseList(event)
    );

    this.menu.header.addEventListener("keydown", (event) => {
      this.traverseButtons(event);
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

    /* Trap Keyboard Focus */
    this.menu.slide_list.addEventListener("keydown", (event) => {
      if (event.key === "Tab" && !event.shiftKey) {
        event.preventDefault();
        this.menu.header.querySelector('[tabindex="0"]')?.focus();
      }
    });
    this.menu.header.addEventListener("keydown", (event) => {
      if (event.key === "Tab" && event.shiftKey) {
        event.preventDefault();
        this.menu.slide_list.querySelector('[tabindex="0"]')?.focus();
      }
    });
  }

  addPluginButton(id, classes, title, callback) {
    const button = document.createElement("button");
    button.id = id;
    button.classList.add("fa-button", ...classes.split(" "));
    button.title = title;
    button.setAttribute("aria-label", title);
    button.setAttribute("tabindex", "-1");
    button.addEventListener("click", callback);
    this.menu.header.appendChild(button);
    button.setLabel = function (value) {
      button.setAttribute("aria-label", value);
      button.title = value;
    };
    return button;
  }

  clearCurrentSlideMark() {
    let listItems = this.menu.slide_list.childNodes;
    for (let item of listItems) {
      item.querySelector("a").removeAttribute("aria-current");
      item.querySelector("a").setAttribute("tabindex", "-1");
    }
  }

  setCurrentSlideMark(slide) {
    if (!slide) {
      slide = this.reveal.getCurrentSlide();
    }
    let id = slide.id;
    let item = this.getListItemByID(id);
    if (item) {
      item.querySelector("a").setAttribute("aria-current", "page");
      item.querySelector("a").setAttribute("tabindex", "0");
    }
  }

  updateCurrentSlideMark(slide) {
    this.clearCurrentSlideMark();
    this.setCurrentSlideMark(slide);
  }
}

const printMode = /print-pdf/i.test(window.location.search);

const plugin = () => {
  return {
    id: "decker-menu",
    getSlideList: undefined,
    getListItemByID: undefined,
    updateCurrentSlideMark: undefined,
    addPluginButton: undefined,
    init(reveal) {
      if (printMode) return;
      const menu = new SlideMenu("TOP_LEFT", reveal);
      menu.localization = {
        open_button_label: "Open Navigation Menu",
        home_button_label: "Go to Index Page",
        search_button_label: "Toggle Searchbar",
        print_pdf_label: "Print PDF",
        toggle_colors_label: "Toggle Color Mode",
        toggle_fullscreen_label: "Toggle Fullscreen Mode",
        close_label: "Close Navigation Menu",
        no_title: "No Title",
        print_confirmation: "Leave presentation to export it to PDF?",
        navigationmenu_label: "Navigation Menu",
        navigation_list_label: "Slide List"
      };

      let lang = Decker.uiLanguage();

      if (lang === "de") {
        menu.localization = {
          open_button_label: "Navigationsmenü öffnen",
          home_button_label: "Zurück zur Materialübersicht",
          search_button_label: "Suchleiste an-/ausschalten",
          print_pdf_label: "Als PDF drucken",
          toggle_colors_label: "Farbmodus umschalten",
          toggle_fullscreen_label: "Vollbildmodus an-/ausschalten",
          close_label: "Navigationsmenü schließen",
          no_title: "Kein Titel",
          print_confirmation: "Seite verlassen, um sie als PDF zu exportieren?",
          navigationmenu_label: "Navigationsmenü",
          navigation_list_label: "Folienliste"
        };
      }

      menu.initializeButton();
      menu.initializeMenu();

      document.body.prepend(menu.menu.container);

      this.getSlideList = () => {
        return menu.getSlideList();
      };

      this.getListItemByID = (id) => {
        return menu.getListItemByID(id);
      };

      this.addPluginButton = (id, icon, title, callback) => {
        return menu.addPluginButton(id, icon, title, callback);
      };

      this.updateCurrentSlideMark = (slide) => {
        menu.updateCurrentSlideMark(slide);
      };

      reveal.addEventListener("slidechanged", (event) => {
        menu.updateCurrentSlideMark(event.currentSlide);
      });
      reveal.addEventListener("ready", () => {
        menu.updateCurrentSlideMark();
      });

      if (!reveal.hasPlugin("ui-anchors")) {
        console.log("no decker ui anchor plugin loaded");
        return;
      }
      let anchors = reveal.getPlugin("ui-anchors");
      anchors.placeButton(menu.open_button, menu.position);
    }
  };
};

export default plugin;
