# Revision History for Decker

## decker 0.15.0

- Breaking changes:
    - `chatty.server` is now the URL the Chatty proxy is mounted at; Decker no longer appends `/chatty`. Recompile decks after adjusting the value, e.g. `https://example.org/chatty`.
    - `decker chatty` and `decker publish` no longer talk to OpenAI directly and no longer need `OPENAI_API_KEY`. Vector store requests go through the Chatty proxy, signed with the key from `chatty-key.json`.
    - The `--poser` option is gone. Uploaded recordings are only stored; `decker crunch` makes the MP4.
    - Code includes: fragment names now match exactly, so `#set` no longer selects a `---8<--- setup` marker.
    - d2 diagrams are no longer drawn in sketch mode by default, since sketch textures make PDFs huge and slow. Add `--sketch` to `external-tools.d2.arguments` to get the old look.
    - In accessibility mode, formula speech is off by default, also when slides are opened with `?a11y`. Select a formula with **Tab** and press **s** to start speech output.
    - The CSS variable `--header-color` is now `--heading-color`. The old name still wins if a deck sets it.
    - Zooming into slide elements is triggered by triple-click (new default) or Alt-click (`zoom.trigger: tripleClick | altClick`). Double-click no longer zooms, since it blocked selecting words; decks configured with `doubleClick` fall back to triple-click with a warning in the browser console.
    - Live captions are switched on with `decker-plugins.live-captions: true` instead of `live-captions: true`. The old key is ignored, except by the `nwburg` pack.
    - The `ui-anchors` plugin only offers `placeButton(button, position)`; `addTopLeftButton`, `addTopRightButton`, `addBottomLeftButton`, `addBottomCenterButton` and `addBottomRightButton` are gone. Plugins of resource packs that use them must switch to `placeButton`.

- Math:
    - Upgrade to MathJax 4.1.3.
    - Incremental equations (`.math-incremental`):
        - Equation numbers are revealed together with their row.
        - Rows of `aligned` or `split` inside a numbered `equation` are revealed row by row.
        - Rows marked with `\notag` inside a numbered `align` are revealed as well (previously they were always visible).
        - Rows of matrices nested inside an equation are no longer revealed as separate steps.
        - Toggling accessibility mode no longer hides rows that were already revealed.
    - Math inside details blocks (`.details`) is now rendered in decks. Pages still render it only when the block is opened, to keep startup fast.
    - Pages: equation numbers and references inside details blocks continue correctly; blocks that are open from the start are now typeset.
    - Generated index pages that render math (tudo) load MathJax again.
    - Decks and pages start even if MathJax fails to load or render. The error is reported in the browser console, which also shows how long MathJax took to load and to render.
    - Formula speech follows the language of the deck (`lang`), or the browser's language if none is set, and supports all languages of MathJax (af, ca, da, de, en, es, fr, hi, it, ko, nb, nn, sv). Previously regional variants like `de-DE` got English.
    - Switching on accessibility mode during a presentation also enables Braille output, as opening with `?a11y` does.

- Whiteboard:
    - Reworked tools panel: buttons grouped into tools, edit, page and file; a corner mark shows which pen's settings are selected; clicking the selected pen opens its settings.
    - One save button that saves immediately and shows the save status (unsaved, failed, unavailable). The auto-save toggle is gone; `whiteboard.autosave` remains.
    - Redo button and shortcuts (**Ctrl/Cmd+Shift+Z**, **Ctrl/Cmd+Y**). The trash button and the **Delete** key ask whether to delete the annotations on this slide or on all slides.
    - Drawing modes: **Shift** draws straight lines and polygons (double-click closes), **Alt** draws closed, filled strokes. The eraser with **Alt** erases everything inside a lasso, also hits fills, and no longer skips thin strokes on fast swipes.
    - Laser strokes are no longer clipped at the slide border. `whiteboard.lasercolor` sets the laser color (default red); `whiteboard.lightsaber: true` replaces the laser cursor with a 3D lightsaber.
    - Annotations are only loaded and saved for decks; strokes drawn during an upload stay marked as unsaved.
    - Saving no longer fills the downloads folder: with the local Decker server, annotations are downloaded only if the upload fails.
    - The eraser no longer removes strokes hidden until a later fragment. Slides with extra pages keep their full width next to the scrollbar. Pen and eraser cursors follow window resizes. Keys `1` to `7` ignore colors missing from a custom `whiteboard.colors`.

- Quizzes:
    - Quizzer: balanced grid of choice buttons with letter tabs, tinted answer colors, and solution popovers anchored at the quiz element. Assignment quizzes show their categories as drop zones; free-text answers show the reason of the entered answer.
    - Fixed quiz answers being marked wrong after reloading a published deck in Firefox.
    - Fixed audio settings of the quizzer.
    - Upgrade the socket.io client of the quizzer to 4.8.4.
    - Decks load the word cloud and Sankey libraries of the quizzer only when `decker-plugins.quizzer` is on.

- Live code:
    - The new `result` attribute places the result of a live code block without growing the slide: `split`, `flip`, `overlay`, `float`, `reserve` (with `result-height`) or `below` (the old behavior). The default `auto` splits code boxes of six or more lines and flips smaller ones.
    - Fixed line breaks in results.
    - Upgrade highlight.js to 11.13.0. All 194 languages of the stock release are available (before: 58).

- Sage cells:
    - Sage cells (`.sageCell`) are compiled by Decker instead of a plugin of the `mario` and `tudo` packs, so they work with all resource packs, on pages and in handout mode.
    - Code containing `<`, `&` or `</script>` is shown and run unchanged. Math in the text between the code blocks is rendered.
    - The *Evaluate* button and the iframe title follow the deck's language (`lang`).
    - Text and code in Sage cells use the fonts of the slide or page around them.
    - `sage.server` selects the SageMathCell server, e.g. one run by the university (defaults to `https://sagecell.sagemath.org`).
    - If the server cannot be reached, a cell shows its code as text below a message, instead of an empty box.
    - Math in Sage cells is rendered by Decker's MathJax, with the `math` settings and macros of the deck, instead of a MathJax loaded from a CDN. The Google Analytics script that SageMathCell inserts is blocked.
    - `r` selects R, besides `rr`. A code block in another language runs as Sage and is reported as `sage-unknown-language`.

- GeoGebra:
    - Upgrade the bundled GeoGebra apps to 5.4.940. Only the build that Decker uses is shipped, so the support files are about 50 MB smaller.

- Icons:
    - Upgrade Font Awesome to 7.3.1.

- 3D models:
    - Upgrade model-viewer (for `.glb` and `.gltf` files) to 4.4.0, with three.js r183.

- Slides and pages:
    - Layout areas (e.g. `{.left}`) declared more than once on a slide are now concatenated instead of only the first being used.
    - Speaker notes headers (`## Title {.notes}`) are now also recognized after a `. . .` pause and inside fenced divs, and a notes section ends at the next pause.
    - Videos and iframes on pages are loaded lazily in all resource packs, and iframes unload when scrolled out of view.
    - Interface labels follow the browser's language (`de-DE`, `de-AT`, … now get German labels) and no longer mix German and English within one deck.
    - The navigation menu is a native modal dialog: the page behind it is inert, **Esc** closes it and focus returns to where it was. In the slide list, **Home**/**End** jump to the first/last slide. Opening or closing it no longer re-syncs the deck (slide backgrounds were rebuilt, a deck's own `keyboard` setting was lost), its search button opens the search bar instead of toggling it, and **Print PDF** asks in Decker's own dialog.
    - Videos with a start time (`start=`) no longer jump back to it when resumed after a pause; start times may have fractions or minutes (`1.5`, `1:30`).
    - Links to slides of the same deck (`#id`) open in the same tab instead of a new one.
    - "Continue on slide …?": **Space** no longer skips a slide, **Esc** closes the dialog, and it also closes when scrolling to another slide in handout mode.
    - Handout mode: **H,H,H** leaves it again, **Space**/**Shift+Space** scroll by a page, and embedded content (iframes, videos) is only unloaded when it is more than half a screen away, so small scrolls no longer reset it. The current slide (URL, menu, progress, slide shown when leaving handout mode) follows scrolling instead of lagging one slide behind.
    - Decker's dialogs (e.g. clearing the whiteboard, deleting questions, exporting a PDF) are plain `<dialog>` elements, so they also work in Safari. **Enter** activates the focused button instead of always the first one, and a dialog closed by the browser counts as canceled. The default button is focused when the dialog opens, and an icon shows whether it is an information, question, warning or error.
    - Live captioning (`live-captions: true`) can be stopped also without a caption server, shows text while it is still being recognized, no longer cuts sentences at short speech pauses, accepts language names in `speech-recognition-language`, stops with a message when the microphone is not available instead of restarting endlessly, and waits longer between restarts after network errors. Where the browser offers it, speech is recognized on the device (Chrome 139+): no audio is sent to a server. The start dialog tells which of the two is used, offers to install a missing language pack (the server is used until it is ready), and lets you pick the microphone (Chrome, Edge; the same one as for recordings is preselected), which then runs with echo cancellation and noise suppression. The caption window uses the deck's font, colors and buttons, has buttons (and **+**/**-** keys) for the text size and for light/dark mode, and remembers both.
    - `date: today` shows the local date instead of the UTC date.
    - The image comparison slider follows the pointer also over captions and on scaled slides.
    - Decks work with browser storage blocked; the last slide and progress are then not kept.
    - Toggling presenter mode no longer fails in print mode or without the navigation menu.
    - Zoom: **Esc** zooms out, and so does resizing the window. Clicks in text fields, buttons, editable code and on the active whiteboard never zoom.
    - Search: the input is searched as a phrase, also with umlauts and special characters (`größe`, `c++`), and no longer in speaker notes or hidden screen-reader text. **Ctrl/Cmd+F** always opens the search, **Enter** after reopening or pasting searches again. The search runs while typing, starts at the current slide, steps through single matches (also inside fragments, which are then shown) and highlights the current one.
    - Whiteboard: while zoomed in, laser strokes, the eraser lasso and the lightsaber follow the pointer instead of appearing far off.
    - Jingles: switching between jingles no longer leaves a frozen frame of the previous one, pressing the same shortcut again or **Esc** stops a jingle, up to 9 jingles (**Ctrl+Shift+Alt+1** to **9**), `vol: 0` mutes a jingle, and a missing video file is reported clearly.

- Charts:
    - Upgrade to Chart.js 4.6.5.
    - Charts appear in PDF exports (they had size 0 before).
    - `&`, `<` and `>` in labels are shown as written instead of as entities.
    - Title, stacking and log scale are merged into the chart options instead of replacing the plugins and scales of a JSON configuration. Log scale works on the value axis, also for horizontal bars.
    - Percentage widths are applied once (`70%` no longer became `49%`).
    - Empty CSV cells become gaps, dataset labels are trimmed and CRLF line endings are accepted. `data-chart-src` reports HTTP errors, JSON errors name the chart's slide.

- Feedback:
    - The feedback panel is a native modal dialog: the page behind it is inert, **Esc** closes it and focus returns to where it was.
    - Editing or answering can be canceled; deleting questions and answers asks for confirmation in Decker's dialog; failed requests show an error, and a failed send keeps the text.
    - Questions and answers are sanitized; answer links must be http(s).
    - Admin login is a regular form (password managers, **Enter** submits); one button logs in and out.
    - Screen-reader labels for the input, answer links and vote counts; non-admins see the answered state as a label instead of an inactive button.
    - Slide menu badges update after marking questions answered or deleting answers.
    - Fewer server requests; the handout loads all questions at once and updates them after changes.
    - Opening or closing the panel no longer re-syncs the deck (slide backgrounds were rebuilt, a deck's own `keyboard` setting was lost), and keys used in the panel no longer scroll the handout behind it.
    - Fixed questions being stored under a different deck when the URL had a query (e.g. `?a11y`).

- PDF export:
    - Pages can be exported to PDF (`*-page.pdf`, `decker page-pdf`).
    - Slides whose content is too large are scaled down to fit on one page (`reveal.pdfFitOverflow: false` turns this off).
    - Links to decks and pages point to their PDF versions; `publish.base-url` sets the URL they resolve against.
    - Backgrounds cover the whole page; editor links and live-code buttons are hidden; vertical stacks print correctly.
    - Chrome and the server are started per export on free ports.
    - Scaled slides no longer lose parts of their content (text, chart canvases) in the PDF, and slides that end just below the page no longer get a second, blank page.
    - PDFs are always exported in light mode, also when the system uses dark mode.
    - Decks in subfolders get the right PDF title; footers and video poster frames are placed reliably.

- Publishing:
    - `decker publish [KIND ...]` additionally builds and publishes the given kinds of targets (`pdf`, `page-pdf`, `handouts`). `publish.include` sets them in `decker.yaml`.
    - In lecture mode (`-l`), the values below `publish.lecture-mode` override other meta values, e.g. to disable Chatty in lecture mode.

- Chatty:
    - Upgrade marked, which renders the answers, to 18.4.5.
    - Upgrade DOMPurify to 3.5.3. It sanitizes Chatty's answers and the questions and answers of the feedback plugin and handouts.
    - Launcher, bot and user avatars, display names and help texts can be configured below `chatty.identity`.
    - `chatty.scale-font` scales the dialog with page and slides.
    - Sources of rendered diagrams and included code are now part of the vector store; content with class `comment` is left out.
    - Files in `chatty.extra` that OpenAI does not accept (and dotfiles) are skipped instead of aborting the sync.
    - Decks are rebuilt when `chatty.instructions` or `chatty-key.json` change.
    - Fixed streaming and rendering of responses; output is sanitized.

- Recordings (explain plugin):
    - Upgrade video.js to 8.24.1.
    - Uploads of large recordings no longer slow down quadratically, and a failed conversion no longer loses the recording.
    - `decker crunch` no longer joins recordings of decks that share a name prefix.
    - Microphone, camera and desktop audio are released after recording; slide changes are ignored while a recording is paused.

- Resource packs and theming:
    - `support/css/pack.css` is loaded after the Decker styles in all templates, as a hook for resource packs.
    - `--resource-base=URI` replaces the base resource pack, e.g. to test changes to it.
    - Dialogs for plugins and resource packs: `showInfoDialog`, `showQuestionDialog`, `showWarningDialog` and `showErrorDialog(title, content, options)`. `showInformation` and `showChoice` are deprecated; `showDialog` remains for the `alert` and `success` severities. New CSS variable `--color-question`.
    - mono: palette-based colors, Noto Sans and JetBrains Mono fonts, exam questions on pages, Chatty in the style of the slides.
    - tudo: logos on the title page (German/English TU logo, logos can be links), styled dialogs, optional glass look for buttons. tudo decks use Decker's `deck-plugins.html`, so the `decker-plugins` switches work in tudo, too.
    - `decker-plugins.quiz` starts the old quiz plugin (checkbox lists on slides with class `quiz`) and defaults to `false`; before, it was loaded but never started. tudo turns it on.
    - `decker-plugins.examiner` switches the plugin for exam questions in decks (default `true`, `false` in tudo).
    - Star Wars theme for decks (`decker-plugins.starwars: true`, options below `starwars`), in the packs that use Decker's plugin list (`decker`, `mono`, `tudo`).

- Development server and build:
    - The development server shows a "compiling ..." banner during rebuilds (`compiling-banner: false` turns it off).
    - The index is no longer rebuilt on every source change, only when a title, date, author, etc. actually changes.
    - Index page: fixed deck links outside the icon grid stopping the page setup. Only decks of the project get mode links, progress and keyboard navigation; progress updates when another tab changes it.
    - Live reload also works on `127.0.0.1` and `[::1]`. Decks whose meta data cannot be loaded report it in the browser console and still start.
    - Content problems that do not fail the build (e.g. unknown citations) are reported as diagnostics; `--strict` (or `strict: true`) makes them fail the build.
    - `decker info --json` prints project facts, `decker agent-guide [TOPIC]` prints a guide for coding agents.

- Documentation:
    - A new users' guide covers getting started, slide layout, media, interactive features, resource packs and theming, publishing, the command line and all YAML keys.

- Installation:
    - Linux ARM64 binaries (e.g. for Linux containers on Apple Silicon) are built with the "latest" release.

## decker 0.14.0

- Accessibility Improvements:
    - Decks:
        - Improved keyboard-navigation in navigation and feedback menu:
            - Elements are semantically grouped
            - TAB navigates between groups
            - Arrow keys navigate inside the group
            - Inside the feedback menu, each message is selectable and selecting a message allows usage of the buttons for the message
            - Touch and mouse interaction is unaffected
        - The feedback menu icon is now a speech bubble to make it clearer that it is a tool for conversation
        - The fullscreen button of an embedded document is now always visible
        - The handout mode now allows for proper scrolling with the arrow keys
        - The handout mode now displays conversations from the feedback menu beneath each slide if they exist
        - The title of a slide now contains a hidden counter to inform screenreaders on which slide they are on
        - A slide with additional whiteboard pages can now be scrolled through with Arrow Up/Down, Page Up/Down and Space, if focused or if focus is inside the scrollable slide - usual trappings of iframes within the slide stay and are subject to the designer of the embedded element.
        - Added localisation to several interface elements, most notably the whiteboard plugin
        - Small changes to the "continue where you left" dialog:
            - The dialog now stays onscreen until the user interacts with it or the slides so slow readers can process its message
            - The dialog options are now focused automatically when the slides are opened and the TAB key is trapped until the user does anything: Any other button or interaction with the slides closes the dialog as usual
        - Keyboard strokes that are not handled by the integrated presentation video are no longer suppressed
    - Index:
        - Added option for a color theme swapper to the index
        - Inserted icons to different display modes of the linked decks are now modal so keyboard uses don't have to skip through several links to get to the next deck in the table:
            - TAB focuses on the link group
            - Enter selects the link group
            - Right and Left Arrow keys navigate between link options
            - Up and Down Arrow keys navigate between rows
        - Improved keyboard navigation of the fuzzy-search:
            - Entering terms now updates a label that displays the search result amount
            - Submitting the term navigates keyboard focus into the display to move on from there
        - Added the boolean option 'index.manual' to insert a default manual to the tudo-resource pack
        - Added the boolean option 'index.search' to insert the fuzzy-search details element to any index by default
        - Added the boolean options 'index.searchShowsDeckTitle' and 'index.searchShowsDeckSubtitle' to indicate how fuzzy-search results should be displayed.
        - Several changes to the look and feel of the autogenerated index

- Search Plugin Improvements:
    - Fixed several bugs
    - Added several interface elements:
        - Added a display for the amount of search results
        - Added navigation buttons to move forwards and backwards
        - Added a close button

- Functionality changes:
    - Screen recording can only be started when in presenter mode

- Upgrade MathJax to version 4.0
    - Offers better accessibility features, which are enabled if slides are opened in a11y-mode
    - Allows to choose between several fonts in YAML, see also
      [here](https://docs.mathjax.org/en/latest/output/fonts.html). The font can be
      selected in YAML, the default is `newcm`, which is also MathJax4's new default.
      The previous font of MathJax3 is `tex`. Other options are `fira` and `asana`.
``` yaml
math:
  font: newcm  # other options are "tex", "fila", and "asana"
```

- Add a new "quizzer" plugin:
    - Handles divs that have the following classes akin to the quiz-wue plugin:
        -  `.quizzer`, `.quizzer.choice`, `.quizzer-choice`, `.quizzer-mc`, `.quizzer-multiple-choice`,
        - `.quizzer.selection`, `.quizzer-selection`, `.quizzer-ic`, `.quizzer-item-choice`,
        - `.quizzer.assignment`, `.quizzer-assignment`, `.quizzer-match-items`, `.quizzer-mi`,
        - `.quizzer.freetext`, `.quizzer-freetext`, `.quizzer-free-text`, `.quizzer-ft`,
    - These correspond to the quiz types:
        - Multiple-Choice (Buttons)
        - Selection (Drop-Down-Menu)
        - Assignment (Drag & Drop or Click & Assign)
        - Freetext (Text Input)
    - Renders interactive elements similar to the old quiz-wue plugin to the page:
        - The plugin tries to imitate the old behavior as best as possible, though the old plugin has some unexpected behavior that causes especially nested markdown code to not be handled at all by the old filters.
    - Interacts with a new quizzer backend, hosted on [quiz.jetzt](quiz.jetzt).
    - Presenter Mode allows for polling the audience with all 4 quiz types:
        - Has a connection indicator that tells the host if the connection is established.
        - Broken connections can be reestablished thanks to `socket.io` sockets.
        - Starting a poll displays two QR-Codes to the side:
            - Hover to enlarge and display quiz ID
            - Click to display very large QR-Code in the center of the screen
        - Poll results are available for all quiz types:
            - Multiple-Choice: Single Bar-Chart
            - Selection: One Bar-Chart per Select-Box
            - Assignemnt: Sankey-Diagram
            - Freetext: Word-Cloud
        - Sound cues can be configured with the quizzer.audio.start, .loop and .end configurations:
            - The string `'default'` selects the built-in audio files.
            - Expects a path to the audio file to be played at the beginning, loop or end of a poll.
            - `volume` can be configured to change the volume of the sound cues.
    - Configuration of plugin is available thus:
``` yaml
quizzer:
  url: 'https://quiz.jetzt'
  audio:
    start: 'default'
    loop: 'default'
    end: 'default'
    volume: 0.75
```

- External tools can now be configured in the decker.yaml:
    - Each external tool can be directly configured for all operating systems or have individual cases for `windows`, `linux` and `macos`.
    - The configuration of each tool defines the command to execute the external program call and the list of arguments to be passed to the called program.
    - Each argument should be its own entry in the arguments list.
    - You can use the placeholders `${input}` and `${output}` to pass the file names in the argument list.
    - As an example, here is the default configuration of calling the external gnuplot tool:
``` yaml
external-tools:
  gnuplot:
    command: "gnuplot"
    arguments:
      - "-d"
      - "-e"
      - "set terminal svg"
      - "-e"
      - "set output '${output}'"
      - "${input}"
```
    - Each tool is either called during conversion from markdown to html or triggered by an explicit operation of decker:
        - rsync: Called by `decker publish` to transfer files from the local machine to a remote host.
        - gnuplot: Called during markdown compilation to pre-render a code-block marked by `.render .gnuplot`.
        - plantuml: Called during markdown compilation to pre-render a code-block marked by `.render .plantuml`.
        - mermaid: Called during markdown compilation to pre-render a code-block marked by `.render .mermaid`.
        - dot: Called during markdown compilation to pre-render a code-block marked by `.render .dot`.
        - pdflatex: Called during markdown compilation to pre-render a code-block marked by `.render .tex`.
        - chrome: Program used to trigger a print-to-pdf call of the slides.
        - mp4towav: Program used by `decker transcribe` to convert existing `.mp4`-recordings to `.wav` so `whisper` can accept the recordings for transcription.
        - whisper: Program used to generate subtitles for the recordings by `decker transcribe` as well as perform automatic translation to english for these subtitles.
        - tomp4-copy: Program used by `decker crunch` to transcode `.webm` files to `.mp4` files.
        - tomp4-transcode: Program used by `decker crrrunch` to transcode `.webm` files to `.mp4` files while also doing several codec transformations.
        - tomp4-concat: Program used by `decker crunch` to concatenate multiple recordings to a single file.
    - The input and output of the rendered-code-block programs are temporary files that are copied to their final destination after conversion.
  
- Palette for charts can now be defined in YAML in `chart.colors`. 
  For this to work, disable the color plugin of Chart.js.
  ``` yaml
  chart:
    colors:
      - #ff0000
      - #00ff00
      - #00ff00
    defaults:
      plugins:
        colors:
          enabled: false
  ```

- The colorscheme ("light" or "dark") can now be enforced in YAML. Simply add
    ``` yaml
    colorscheme: "light"
    ```
    or `colorscheme: "dark"` to your YAML settings.

-   The feedback menu now has a "send" button.
-   The admin login button in the feedback menu is now clearly visible and also has a button to send the login request.

- Add a legend to the feedback menu that is only visible on mobile devices (small screens).
-   Decks can now be accessed in Presenter, Handout and A11Y Mode directly
    by appending ?presenter, ?handout or ?a11y to the deck's url.

-   The index page can now insert direct links to Presenter, Handout or A11Y
    Mode.
    Which of these is displayed can be configured with:

    ``` yaml
    index:
      progress: true
      links:
        - a11y
        - handout
        - presenter
    ```

-   Handout Mode now supports zooming by the (-)/(+) buttons in the
    top right corner. In addition, if the slides are zoomed away from,
    they center while if they are
    zoomed in they attach to the left side of the screen to properly
    allow scrolling the page. (Previously they fell out of the left side
    of the viewport).

-   All modes (presenter, handout, a11y) as well as functions accessible
    only by keyboard inputs (recorder) are now accessible through buttons
    in the main navigation menu. This solves the issue of some lecture
    halls not providing a keyboard.

-   The settings menu has been removed and replaced by a single
    light / dark mode switch.

-   Zooming in/out of a slide element is by default triggered via 
    double-click (left mouse button). It can now be configured to react on 
    double-click, triple-click, or alt-click (alt-key and left mouse).

    ``` yaml
    zoom:
      trigger: { "doubleClick" | "tripleClick" | "altClick" }
    ```

-   Decker slides can now be installed as progressive web apps (PWAs). We don't
    cache the content locally, so consumers of published slides still need
    internet connection. But the PWA mechanism allows to add slides to the
    home-screen (for iOS) or as an app shortcut (Chrome, Safari).

-   The whiteboard can now be configured to automatically switch on (when a
    pen-hover is detected) and off (two seconds after pen-up event). While it is
    convenient not having to toggle the whiteboard manually, it also means that
    one cannot use a pen to interact with elements on the slide. By default this
    feature is disabled. To enable, use this setting:

    ``` yaml
    whiteboard:
      autotoggle: true
    ```

-   Remove inert polyfill, since the inert feature is now supported in
    up-to-date browsers.

-   `column-1-2-3` DIV style columns are now detected recursively.

-   Files can be excluded from file watching using glob patterns:

    ``` yaml
    watch:
        exclude: 
            - "**/*.swp"
            - "**/~*"
    ```

-   The new command `decker transcribe` transcribes all recorded videos to
    `.vtt` files that are available with the integrated video player. The
    recorded language must be configured explicitly, default is German. By
    default, both German and English subtitles will be generated. In order to
    use this, install [whisper.cpp](https://github.com/ggerganov/whisper.cpp).
    On MacOS, we recommend installing it via homebrew:

    ``` bash
    brew install whisper.cpp
    ```

    In addition, download the language model from 
    [here](https://huggingface.co/ggerganov/whisper.cpp/tree/main).
    We recommend the model `ggml-large-v3.bin`, which by default should be
    installed in `/opt/whisper/ggml-large-v3.bin`.
    Those are the configuration options:

    ``` yaml
    # whisper.cpp default transcription settings
    whisper:
      # path to the (big) language model
      model: /opt/whisper/ggml-large-v3.bin
      # the recorded language (e.g., "de" or "en")
      lang: de 
    ```

-   Move `rsync` configuration entirely to `decker.yaml`.

    This will certainly break projects that define their own rsync options. They
    will have to add the removed options to their local rsync options list:

    ``` yaml
    publish:
    rsync:
        options:
        - "--recursive"
        - "--copy-links"
        - "--delete"
        ...
    ```

-   The title attribute on links and images is used as the `aria-label`, there
    are no more tooltips on links and images.

-   The title slide can now be extensively customized with multiple authors,
    institutions and logos. For example:

    ``` yaml
    authors:
    - name: 'First Author'
        url: 'https://example.com/first'
        affiliation: # 'First Department'
        name: 'First Department'
        url: 'https://example.com/first-dep'
        logo: '/test/decks/assets/dummy-long.png'
    - name: 'Second Author'
        url: 'https://example.com/second'
        affiliation: 'Second Department'
    - 'Third Author'
    ```

-   The use of `highlight.js` for code syntax highlighting is no longer
    supported. Use Pandoc highlighting by setting `highlight-style:` to
    something. To see supported highlight styles do

    ``` sh
    pandoc --list-highlight-styles
    ```

-   3D *glTF* files (https://www.khronos.org/gltf/) can now be embedded using
    Googles *model-viewer* (https://modelviewer.dev/):

    ``` md
    ![Expressive Robot (with autoplay)](assets/robot.glb){autoplay=1}
    ```

-   Decks can be switched to *handout mode* during presentation. All slides will
    be shown in one linearly scrollable HTML document view. Special handout
    versions of decks are no longer created by default.

-   Static resources can now be listed as file or directory paths in the
    variable `static-resources`. Directories are traversed recursively, adding
    all contained files to the list.

-   *Examiner* style poll (the ones loaded from YAML files) results can now be
    saved if running off a local Decker server (`decker -S`). They are stored in
    `*-poll.json` files alongside the presentation sources. Enable with:

    ``` yaml
    save-polls: true
    ```

-   Always generate an index document. If a custom `index.md` is present, the
    generated index is stored as `generated-index.html` alongside the custom
    `index.html`.

## decker 0.13.0

-   Use OKSolar (https://meat.io/oksolar) as default palette for resource pack
    `mono`.

-   Add syntax extensions from Kate (https://kate-editor.org/syntax/) for
    built-in code highlighting by through meta variable
    `extra-highlight-syntax`. For example:

    ``` yaml
    extra-highlight-syntax:
      Asm6502: asm6502.xml
    ```

-   Better messages for errors during template compilation.

-   Save whiteboard annotation when recording stops (`zzz`) and also save them
    to the local download folder.

-   Embed Geogebra (https://www.geogebra.org) apps using standard image
    notation. For Example:

    ``` markdown
    ![Interactive Geogebra](gradient.ggb)
    ```

-   Automatically open recording panel after initiating recording mode ('r').

-   Defer device search until after initiation of recording mode ('r').

-   Block quotes can now have captions and are layouted as a standard media
    element. For example:

    ``` markdown
    > The answer is 42.

    Caption: Douglas Adams, *The Hitchhikers Guide to the Galaxy*
    ```

-   Add the new `nwburg` resource pack containing the JMU templates and styles.

-   Various fixes and enhancements to the `tudo` resource pack.

-   Handle palettes of arbitrary size. The lower half of the palette is treated
    as shades, the upper half as accents.

-   Removed files (like `*-annot.json`) are now also removed from `public`.

-   Add `decker purge` command. There two cleanup commands now:

    -   `decker clean` - removes `public`.
    -   `decker purge` - also removes `.decker` (which contains crunched MP4s)

-   Rename: `decker-engine` is now `feedback`.

-   Handouts are not built by default anymore. Use `decker handouts` explicitly.

-   Additional math macros have been removed from the default resource pack. Use
    your favorite resource pack or `decker.yaml` to define them.

-   Decks that have `draft: true` or whose deck ids are the `no-index:` list are
    removed from the search index.

-   Use GPL-3.0 license.

-   Add the `tudo` resource pack.

-   Add template macros. For example:

    ``` yaml
    assign: |
      <a class="index-name" title="HTML Seite" href="assignments/:(url)-page.html">:(title)
      <i class="fas fa-file-code"></i></a>
    ```

    can be invoked as

    ``` markdown
    [@assign](a05 "Aufgabe 5")
    ```

    and yields

    ``` markdown
    <a class="index-name" title="HTML Seite" href="assignments/a05-page.html">Aufgabe 5<i class="fas fa-file-code"></i></a>
    ```

-   Add dynamic Lua filters for the Pandoc AST. For example:

``` yaml
pandoc:
  filters:
    before:
    - upcase-h1.lua
```

with `upcase-h1.lua` containing:

``` lua
local text = pandoc.text

function Header(el)
    if el.level == 1 then
      return el:walk {
        Str = function(el)
            return pandoc.Str(text.upper(el.text))
        end
      }
    end
end
```

transforms:

``` markdown
# A Lua Plugin {.columns}
```

to:

``` markdown
# A LUA PLUGIN {.columns}
```

-   Use *Scotty* instead of *Snap* as a webserver.

-   Add a separate `template/index.html` template and `support/css/index.css`
    for the index page.

-   Render blocks and DIVs with class `details` as
    `<detail><summary> ... </summary> ... </detail>`

-   Whiteboard uses all 16 palette colors in light and dark mode. The whiteboard
    button is only shown in presenter mode.

-   There is a presenter mode now (toggle with `ppp`). Currently enables the
    following:

    -   Arm the recording key (\`\`).
    -   Show the whiteboard button.
    -   Start a quiz session with the quiz server, if configured.

-   Panndocs footnotes are now rendered at the end of the slide, wrapped in a
    DIV with class `footnotes`.

-   Many, many bugs have been fixed all around.
