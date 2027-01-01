# Search Plugin

Searches the text of all slides, highlights the matches and navigates between the slides that contain them. Based on [Jon Snyder's search plugin](https://github.com/hakimel/reveal.js/tree/master/plugin/search), ported to the CSS Custom Highlight API.

- `Ctrl+F` (`Cmd+F` on macOS) opens the search dialog, or focuses it if it is already open. In handout mode, it opens the browser's search instead.
- The input is searched after a short pause in typing, or right away with `Enter`. The search goes to the first match from the current slide on.
- `Enter` then goes to the next match, `Shift+Enter` to the previous one. After navigating to another slide, they continue from there. `Esc` closes the dialog.
- The current match is highlighted more strongly than the others.
- The input is searched as a phrase, ignoring case and with any whitespace between its words.
- Text that is not shown on the slides, such as speaker notes or text for screen readers only, is not searched.
- A match inside a fragment shows that fragment.


## License

Copyright Jon Snyder <snyder.jon@gmail.com>, February 2013
Modifed by Mario Botsch, 2019
