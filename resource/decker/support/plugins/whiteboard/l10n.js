/*****************************************************************
 *
 *  Localization of the whiteboard plugin (German and English),
 *  following Decker's UI language
 *
 *  License: MIT license
 *
 ******************************************************************/

const germanLocalization = {
  save_now: "Anmerkungen speichern",
  save_state: {
    saved: "alles gespeichert",
    unsaved: "ungespeicherte Änderungen",
    error: "Speichern fehlgeschlagen",
    unavailable: "Speichern hier nicht möglich"
  },
  toggle_grid: "Raster ein-/ausblenden",
  add_page: "Whiteboard Seite hinzufügen",
  pick_pen: "Stift auswählen",
  pen_settings: "Stifteinstellungen (Farbe & Größe)",
  pick_eraser: "Radierer auswählen",
  pick_laserpointer: "Laser-Pointer auswählen",
  toggle_whiteboard_mode: "Whiteboardmodus umschalten",
  undo: "Letzte Handlung rückgängig machen",
  redo: "Rückgängig gemachte Handlung wiederholen",
  paint_stroke: "Linie zeichnen",
  erase_stroke: "Linie radieren",
  clear_slide: "Folie leeren",
  clear_annotations: "Anmerkungen löschen",
  clear_dialog: {
    title: "Anmerkungen löschen?",
    note: "Das Löschen auf allen Folien lässt sich nicht rückgängig machen.",
    slide: "Diese Folie",
    all: "Alle Folien",
    cancel: "Abbrechen"
  },
  pick_color: "Farbe auswählen",
  pick_radius: "Radius auswählen",
  keybinds: {
    clear: "Whiteboard: Anmerkungen löschen",
    laserpointer: "Whiteboard: Laser-Pointer umschalten",
    eraser: "Whiteboard: Radierer umschalten",
    whiteboard: "Whiteboard: An-/Abschalten",
    color: "Whiteboard: Farbe ",
    radius2: "Whiteboard: Stiftgröße Radius 2",
    radius4: "Whiteboard: Stiftgröße Radius 4",
    radius6: "Whiteboard: Stiftgröße Radius 6"
  }
};

const englishLocalization = {
  save_now: "Save annotations",
  save_state: {
    saved: "all saved",
    unsaved: "unsaved changes",
    error: "saving failed",
    unavailable: "saving not possible here"
  },
  toggle_grid: "Toggle Grid",
  add_page: "Add Page",
  pick_pen: "Pick Pen",
  pen_settings: "Pen Settings (Color & Size)",
  pick_eraser: "Pick Eraser",
  pick_laserpointer: "Pick Laser Pointer",
  toggle_whiteboard_mode: "Toggle Whiteboard Mode",
  undo: "Undo last action",
  redo: "Redo last undone action",
  paint_stroke: "paint stroke",
  erase_stroke: "erase stroke",
  clear_slide: "clear slide",
  clear_annotations: "Delete annotations",
  clear_dialog: {
    title: "Delete annotations?",
    note: "Deleting on all slides cannot be undone.",
    slide: "This slide",
    all: "All slides",
    cancel: "Cancel"
  },
  pick_color: "Pick Color",
  pick_radius: "Pick Radius",
  keybinds: {
    clear: "Whiteboard: Delete annotations",
    laserpointer: "Whiteboard: Toggle laser pointer",
    eraser: "Whiteboard: Toggle eraser",
    whiteboard: "Whiteboard: De-/Activate",
    color: "Whiteboard: Color ",
    radius2: "Whiteboard: Pen radius 2",
    radius4: "Whiteboard: Pen radius 4",
    radius6: "Whiteboard: Pen radius 6"
  }
};

const lang = Decker.uiLanguage();
export const l10n = lang === "de" ? germanLocalization : englishLocalization;
