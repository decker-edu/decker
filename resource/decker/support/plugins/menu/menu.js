/**
 * A rewrite of the Slide Menu, inspired by the Reveal.js Slide Menu Plugin
 * made by Greg Denehy but leaving out a lot of configuration options and adding
 * accessibility features like using the inate polyfill, focus management and
 * proper aria-labels.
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
    this.plugin_buttons = undefined;
    this.glass = undefined;
    this.position = position;
    this.localization = undefined;
  }

  get inert() {
    return this.menu.container.inert;
  }

  set inert(value) {
    this.menu.container.inert = !!value; //force cast to boolean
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
   * Toggles the inert attribute of the menu on or off.
   * @param {*} event
   */
  toggleMenu(event) {
    if (this.inert) {
      this.openMenu(event);
    } else {
      this.closeMenu(event);
    }
  }

  /**
   * Opens the menu by removing inert.
   * @param {*} event
   */
  openMenu(event) {
    if (this.inert) {
      this.inert = false;
      if (this.reveal.hasPlugin("ui-anchors")) {
        const anchors = this.reveal.getPlugin("ui-anchors");
        anchors.setInert(true);
      }
      if (document.documentElement.classList.contains("handout")) {
        document.getElementById("handout-container").inert = true;
      } else {
        this.reveal.getRevealElement().inert = true;
      }
      this.disableKeybinds();
      this.glass.classList.add("show");
      this.menu.close_button.setAttribute("tabindex", "0");
      if (event && event.detail === 0) {
        this.menu.close_button.focus();
      }
      document.querySelector(".decker-menu [aria-current]")?.scrollIntoView({
        block: "center",
        behavior: "instant",
        container: "nearest"
      });
    }
  }

  /**
   * Closes the menu by adding inert.
   * @param {*} event
   */
  closeMenu(event) {
    if (!this.inert) {
      this.inert = true;
      if (this.reveal.hasPlugin("ui-anchors")) {
        const anchors = this.reveal.getPlugin("ui-anchors");
        anchors.setInert(false);
      }
      if (document.documentElement.classList.contains("handout")) {
        document.getElementById("handout-container").inert = false;
      } else {
        this.reveal.getRevealElement().inert = false;
      }
      for (const button of this.plugin_buttons.querySelectorAll("button")) {
        button.setAttribute("tabindex", -1);
      }
      this.enableKeybinds();
      this.glass.classList.remove("show");
      this.open_button.focus();
    }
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
    if (window.Decker.isElectron()) {
      alert("Cannot export PDF in DeckerApp");
      return;
    }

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
   * Changes the way the up, down and escape keys work when a link inside the slide-list is focused.
   * @param {*} event The Keyboard Event
   */
  traverseList(event) {
    function changeFocus(to) {
      const currentItem = document.activeElement;
      currentItem.setAttribute("tabindex", "-1");
      to.setAttribute("tabindex", "0");
      to.focus();
    }
    if (!this.inert) {
      switch (event.code) {
        case "ArrowUp":
          if (
            document.activeElement &&
            document.activeElement.classList.contains("slide-link")
          ) {
            let parent = document.activeElement.parentElement;
            let target = undefined;
            if (parent.previousElementSibling) {
              //target the a inside the previous list item
              target = parent.previousElementSibling.firstElementChild;
            } else {
              // wrap around
              target = parent.parentElement.lastElementChild.firstElementChild;
            }
            changeFocus(target);
            event.preventDefault();
          }
          break;
        case "ArrowDown":
          if (
            document.activeElement &&
            document.activeElement.classList.contains("slide-link")
          ) {
            let parent = document.activeElement.parentElement;
            let target = undefined;
            if (parent.nextElementSibling) {
              //target the a inside the previous list item
              target = parent.nextElementSibling.firstElementChild;
            } else {
              // wrap around
              target = parent.parentElement.firstElementChild.firstElementChild;
            }
            changeFocus(target);
            event.preventDefault();
          }
          break;
        default:
      }
    }
  }

  traverseButtons(event) {
    function changeFocus(to) {
      const currentItem = document.activeElement;
      to.setAttribute("tabindex", "0");
      setTimeout(() => {
        to.focus();
        currentItem.setAttribute("tabindex", "-1");
      });
    }
    if (!document.activeElement) {
      return;
    }
    switch (event.key) {
      case "ArrowLeft":
      case "ArrowUp":
        {
          let target = document.activeElement;
          target = target.previousElementSibling;
          if (!target) {
            target = this.plugin_buttons.lastElementChild;
          }
          changeFocus(target);
          event.preventDefault();
        }
        break;
      case "ArrowRight":
      case "ArrowDown":
        {
          let target = document.activeElement;
          target = target.nextElementSibling;
          if (!target) {
            target = this.plugin_buttons.firstElementChild;
          }
          changeFocus(target);
          event.preventDefault();
        }
        break;
      default:
    }
  }

  /**
   * Instantiates the ui button that opens the menu.
   */
  initializeButton() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<button id="decker-menu-button" class="fa-button fas fa-bars" title="${this.localization.open_button_label}" aria-label="${this.localization.open_button_label}" aria-haspopup="menu" aria-controls="decker-menu">
    </button>`;

    let button = template.content.firstElementChild;
    button.addEventListener("click", (event) => this.toggleMenu(event));
    this.open_button = button;
  }

  /**
   * Instantiates the menu.
   */
  initializeSlideList() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<ul class="slide-list" role="menu" aria-label="${this.localization.navigation_list_label}"></ul>`;
    let list = template.content.firstElementChild;
    let slides = document.querySelectorAll(".slides > section");
    slides.forEach((slide, h) => {
      let subslides = slide.querySelectorAll("section");
      if (subslides.length > 0) {
        subslides.forEach((subslide, v) => {
          let subitem = this.createListItem(subslide, h, v);
          list.appendChild(subitem);
        });
        return;
      }

      let item = this.createListItem(slide, h, undefined);
      list.appendChild(item);

      /* if there is only a single h1 element, 
      or if the slide has class .section, 
      then this is a separator slide. mark it in the menu */
      const h1 = slide.querySelector("h1");
      if (
        slide.classList.contains("section") ||
        (h1 && h1.parentElement.children.length == 1)
      ) {
        item.classList.add("separator-slide");
      }
    });
    this.menu.container.appendChild(list);
    this.menu.slide_list = list;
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
    item.setAttribute("role", "presentation");
    item.dataset.slideH = h;
    if (v !== undefined) item.dataset.slideV = v;
    item.dataset.slideId = slide.id;

    let link = document.createElement("a");
    link.className = "slide-link";
    link.href = "#" + slide.id;
    link.target = "_self";
    link.setAttribute("role", "menuitem");
    link.textContent = title;
    link.addEventListener("click", (event) => this.toggleMenu(event));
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
    if (!title) {
      title = this.localization.no_title;
    }
    return title;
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
    let title = section.textContent.trim();
    if (title) {
      title =
        title
          .split("\n")
          .map(function (t) {
            return t.trim();
          })
          .join(" ")
          .trim()
          .replace(/^(.{16}[^\s]*).*/, "$1") + "..."; // limit to 16 chars plus any consecutive non-whitespace chars (to avoid breaking words)
    }
    return title;
  }

  /**
   * Instantiates the whole menu and adds it to the DOM.
   */
  initializeMenu() {
    let template = document.createElement("template");
    template.innerHTML = String.raw`<nav class="decker-menu slide-in-left" id="decker-menu" role="menubar" aria-label="${this.localization.navigationmenu_label}" inert>
      <div class="menu-header" role="group" aria-label="${this.localization.navigationmenu_label}">
        <button id="decker-menu-close-button" class="fa-button fas fa-times-circle" title="${this.localization.close_label}" aria-label="${this.localization.close_label}" role="menuitem" tabindex="-1">
        </button> 
        <button id="decker-menu-index-button" class="fa-button fas fa-home" title="${this.localization.home_button_label}" aria-label="${this.localization.home_button_label}" role="menuitem" tabindex="-1">
        </button>
        <button id="decker-menu-search-button" class="fa-button fas fa-search" title="${this.localization.search_button_label}" aria-label="${this.localization.search_button_label}" role="menuitem" tabindex="-1">
        </button>
        <button id="decker-menu-color-button" class="fa-button fas" title="${this.localization.toggle_colors_label}" aria-label="${this.localization.toggle_colors_label}" role="menuitem" tabindex="-1">
        </button>
        <button id="decker-menu-fullscreen-button" class="fa-button fas fa-up-right-and-down-left-from-center" title="${this.localization.toggle_fullscreen_label}" aria-label="${this.localization.toggle_fullscreen_label}" role="menuitem" tabindex="-1">
        </button>
        <button id="decker-menu-print-button" class="fa-button fas fa-print" title="${this.localization.print_pdf_label}" aria-label="${this.localization.print_pdf_label}" role="menuitem" tabindex="-1">
        </button>
      </div>
    </nav>`;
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

    this.plugin_buttons = container.querySelector(".menu-header");

    /* Attach callbacks */
    this.menu.home_button.addEventListener("click", (event) =>
      this.goToIndex()
    );
    this.menu.search_button.addEventListener("click", (event) =>
      this.closeMenu(event)
    );
    this.menu.search_button.addEventListener("click", (event) =>
      this.toggleSearchbar()
    );
    this.menu.print_button.addEventListener("click", (event) => {
      if (this.menu.print_button.ariaDisabled === "true") return;
      this.printPDF();
    });
    this.menu.print_button.addEventListener("click", (event) =>
      this.closeMenu(event)
    );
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
      });
    } else {
      // e.g. iPhone Safari: no Fullscreen API
      this.menu.fullscreen_button.ariaDisabled = "true";
    }
    this.menu.close_button.addEventListener("click", (event) =>
      this.closeMenu(event)
    );

    if (window.Decker.isElectron())
      this.menu.print_button.ariaDisabled = "true";

    const colorSetting = window.Decker?.meta?.colorscheme;
    if (colorSetting == "light" || colorSetting == "dark")
      this.menu.color_button.ariaDisabled = "true";

    this.initializeSlideList();
    this.menu.slide_list.addEventListener("keydown", (event) =>
      this.traverseList(event)
    );

    this.plugin_buttons.addEventListener("keydown", (event) => {
      this.traverseButtons(event);
    });

    /* Temporary Solution */
    this.glass = document.querySelector("#glass");
    if (!this.glass) {
      this.glass = document.createElement("div");
      this.glass.id = "glass";
      document.body.appendChild(this.glass);
    }
    this.glass.addEventListener("click", (event) => this.closeMenu(event));

    /* Allow exit with ESC and focus with HOME and END */
    this.menu.container.addEventListener("keydown", (event) => {
      switch (event.key) {
        case "Escape":
          this.closeMenu(event);
          break;
        case "Home":
          setTimeout(() => this.menu.close_button.focus());
          event.preventDefault();
          break;
        case "End":
          setTimeout(() =>
            this.menu.slide_list.querySelector("[aria-current]")?.focus()
          );
          event.preventDefault();
          break;
      }
    });

    /* Trap Keyboard Focus */
    this.menu.slide_list.addEventListener("keydown", (event) => {
      if (event.key === "Tab" && !event.shiftKey) {
        event.preventDefault();
        setTimeout(() =>
          this.menu.header.querySelector('[tabindex="0"]')?.focus()
        );
      }
    });
    this.menu.header.addEventListener("keydown", (event) => {
      if (event.key === "Tab" && event.shiftKey) {
        event.preventDefault();
        setTimeout(() => {
          // this.menu.slide_list.querySelector("[aria-current]")?.focus()
          this.menu.slide_list.querySelector('[tabindex="0"]')?.focus();
        });
      }
    });
  }

  addPluginButton(id, classes, title, callback) {
    const button = document.createElement("button");
    button.id = id;
    button.classList.add("fa-button", ...classes.split(" "));
    button.title = title;
    button.setAttribute("aria-label", title);
    button.setAttribute("role", "menuitem");
    button.setAttribute("tabindex", "-1");
    button.addEventListener("click", callback);
    this.plugin_buttons.appendChild(button);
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

const printMode = /print-pdf/gi.test(window.location.search);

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
          open_button_label: "Navigationsmenu öffnen",
          home_button_label: "Zurück zur Materialübersicht",
          search_button_label: "Suchleiste an-/ausschalten",
          print_pdf_label: "Als PDF drucken",
          toggle_colors_label: "Farbmodus umschalten",
          toggle_fullscreen_label: "Vollbildmodus an-/ausschalten",
          close_label: "Navigationsmenu schließen",
          no_title: "Kein Titel",
          print_confirmation: "Seite verlassen, um sie als PDF zu exportieren?",
          navigationmenu_label: "Navigationsmenu",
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
