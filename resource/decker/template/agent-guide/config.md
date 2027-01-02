# Project configuration (`decker.yaml`)

`decker.yaml` in the project root holds global meta data for every document.
A document's front matter overrides it. `decker info --json` shows the values
that matter to an agent, merged with the resource pack defaults.

```yaml {.decker-example file="decker.yaml"}
title: "Course Title"
author: "Author Name"
lang: en
exclude-directories:           # not scanned for sources
  - code
static-resource-dirs:          # copied verbatim to public/
  - static
experiments:
  fragment-templates: true     # see `decker agent-guide templates`
strict: true                   # fail builds that leave warnings
```

A single value can be set for one build with `-m key=value`, e.g.
`decker -m lang=de public/unit/07-deck.html`.

## Setting up a project

A project is a directory with a `decker.yaml`, which may be empty. Without one, a
build fails with `file does not exist and no rule available: decker.yaml`. A minimal
project is that file and one source:

```yaml {.decker-example file="decker.yaml" project="setup"}
lang: en
```

```markdown {.decker-example file="lectures/01-intro-deck.md" project="setup"}
---
title: Introduction
---

# First slide
```

`decker` then writes `public/lectures/01-intro-deck.html` and `public/index.html`.
`decker --server` also serves `public/` on `http://localhost:8888` and rebuilds on
every change. Look at decks through a server, they do not work from `file://`.

- `lang` defaults to `de`, also for generated labels. Set it for any other language.
- Any directory below the root is searched for sources, except `public`, `chatty`,
  `dist`, `.git`, `.vscode`, `.stack-work` and `exclude-directories`. Exclude
  directories whose files have these suffixes by accident.
- The root is the nearest directory upwards with a `decker.yaml` or `.git`. A nested
  `decker.yaml` does not end the search of the outer project, so `decker example`
  inside a project adds its deck to that project. Use `--project-dir` in scripts.
- Files that a document refers to are copied to `public/`, others are not. List
  those in `static-resource-dirs` or `static-resources`. A listed directory has to
  exist, or the build fails.
- `public/`, `private/` and `chatty/` are generated. Do not edit them, and add them to
  `.gitignore`.
- Output of a removed source stays in `public/` until `decker clean`.
- `decker agent-docs` writes the instructions for agents into the project.

## How values combine

In order of increasing precedence: the defaults of the base pack, the defaults
of the resource pack, `decker.yaml`, its `meta-data` files, `-m`, the front matter,
and the `meta-data` files of the front matter.

- Maps merge key by key.
- Lists are joined, so front matter cannot remove an entry of `decker.yaml`.
- `index.links`, `palette.colors.light`, `palette.colors.dark` and all lists below
  `external-tools` replace the lower value.
- Paths starting with `/` are relative to the project root, others to the file
  that holds them.

## Keys

| Key                    | Meaning                                                      |
|------------------------|--------------------------------------------------------------|
| `resource-pack`        | Resource pack: `exe:NAME` (bundled: `mono`, `mario`, `tudo`, `nwburg`, `wburg`) or a path. Without `exe:`, `mono` means a directory. Only read from `decker.yaml` and `-m`. `wburg` cannot build handouts |
| `meta-data`            | List of further YAML files merged into the meta data         |
| `exclude-directories`  | Paths from the project root, not a name to match anywhere: `archive` keeps `lectures/archive/` |
| `static-resource-dirs`, `static-resources` | Directories, or files and directories, copied to `public/` |
| `watch.exclude`        | Glob patterns that do not trigger a rebuild                  |
| `strict`               | Like `--strict` on every build                               |
| `publish.rsync.destination` | Target of `decker publish`                              |
| `publish.include`     | Extra targets for `decker publish`: `pdf`, `page-pdf`, `handouts` |
| `publish.base-url`    | URL `public/` is published at, e.g. `https://example.org/course/`. In printed decks and pages (PDF), relative links become absolute URLs on it, and links to decks and pages point to their PDFs. Without it, links resolve against the URL the document was printed from, which `decker pdf` loads from a temporary local server |
| `bibliography`, `csl`  | Bibliography file and citation style (`decker agent-guide decks`) |
| `draft`                | Leaves the document out of the search index, `publish --lecture` and `decker chatty`. It is still built |
| `reveal.width`, `reveal.height` | Slide size, 1280 by 720 by default. All of `reveal` goes to Reveal.js |
| `template.css`, `template.js`, `template.js-module` | Lists of files to load in decks and pages. `template.css` is loaded on all generated documents, the scripts are not |
| `template.deck.css`, `template.deck.js`, `template.deck.js-module` | The same for decks only |
| `template.page.js`, `template.page.js-module` | Scripts for pages only     |
| `template.favicon`     | Icon of all generated documents                              |
| `css-variables`        | `block-border-radius: 1em` declares `--block-border-radius: 1em;` |
| `math.macros`          | MathJax macros for decks                                     |
| `index.links`          | Links next to each deck on an index page: `a11y`, `handout`, `pdf`, `presenter` |
| `short-links`          | URL schemes: with `wiki: "https://en.wikipedia.org/wiki/@@"`, `[a](wiki:Foo)` is a link |
| `external-tools`       | Programs Decker runs, `decker check` shows which are found   |

## Plugins and features

`decker-plugins` switches `zoom`, `jingles`, `quiz`, `quiz-wue`, `feedback`, `notes`,
`examiner`, `chatty`, `quizzer`, `live-captions` and `starwars`. `page-features` switches `codapi` and `math-module` for pages
and index pages. Check `config.deckerPlugins` and `config.pageFeatures` in `decker info
--json` before you use such a feature.

- `quiz-wue` is what makes quizzes work. `quiz` is the old implementation (checkbox
  lists on slides with class `quiz`), off by default and on in `tudo`.
- `mono` has other defaults. It turns `quiz-wue` off, among others, so its quizzes do
  not react until you set `decker-plugins.quiz-wue: true`.
- The deck templates of the base pack, `mono` and `tudo` read `decker-plugins`, and
  only the base pack and `mono` read `page-features`. `mario`, `nwburg` and `wburg`
  load a fixed list of plugins, although `decker info --json` still reports the keys.
- `chatty.scale-font: true` gives the Chatty dialog the font size of the page, and in
  decks scales it with the slides. `css-variables: {chatty-font-factor: 0.75}` sets
  its size relative to the slide font. Off by default.

## Theming

```yaml {.decker-example file="decker.yaml" project="theme"}
palette:
  contrast: 0.4                  # strength of the -bg and -fg color mixes
  colors:
    light: ["#fbf7f0", "#efe9dd", "#d8d0c0", "#a39b8b", "#6f675a", "#4f483c", "#2e2a23", "#1a1712",
            "#b3261e", "#c75a11", "#a67c00", "#3f7d20", "#1f7a7a", "#1d5fa8", "#6a4c93", "#7a5230"]
css-variables:                   # both color modes
  block-border-radius: 0.5em
css-light-colors:                # one mode, also replaces single palette colors
  heading-color: "#1d5fa8"
template:
  deck:
    css:
      - /theme.css
```

```css {.decker-example file="theme.css" project="theme"}
:root { --root-font-size: 32px; }
```

```markdown {.decker-example file="intro-deck.md" project="theme"}
# First slide
```

- A palette has 16 `#rrggbb` colors, anything else fails the build. The first 8 run
  from background to foreground (`--shade0` to `--shade7`), the others are accents
  (`--accent0` to `--accent7`, in the order red, orange, yellow, green, teal, blue,
  violet, brown). `light` and `dark` replace the lists of the pack one by one.
- Use `--background-color`, `--foreground-color`, `--heading-color`, `--primary-color`
  and `--code-background-color` for colors, and `--accent0-bg` or `--accent0-fg` for
  mixes.
- `css-variables` cannot change a variable that a later stylesheet sets. The text size
  of slides, `--root-font-size`, is one, so it needs a stylesheet as above. A variable
  that nothing reads, such as `--font-size-base` in most packs, has no effect and no
  diagnostic.
- Stylesheets load in this order: `variables.css`, the declarations from the keys above,
  `deck.css`, `pack.css` of the pack, `template.css`, `template.deck.css`.
- A local pack is a directory with `template/default.yaml` and `support/`, the path
  relative to the root. List it in `exclude-directories`. Do not use a ZIP archive,
  its support files are not copied.

## Title slide

The keys are read from the front matter or from `decker.yaml`. Paths are found
and copied to `public/` automatically:

```markdown {.decker-example file="intro-deck.md" project="title"}
---
title: Introduction
subtitle: The first lecture
date: today
authors:
  - name: Ada Lovelace
    affiliation:
      name: Example University
      logo:
        uri: /logo.svg
        height: 2rem
teaser: /logo.svg
logos:
  - /logo.svg
---

# First slide
```

```xml {.decker-example file="logo.svg" project="title"}
<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1 1"><rect width="1" height="1"/></svg>
```

## Typical layout

```
project/
├── decker.yaml        # configuration
├── index.md           # optional; otherwise an index is generated
├── *-deck.md, *-page.md, *-quest.yaml   (anywhere below the root)
├── templates/         # project fragment templates (optional)
├── public/            # build output (generated, not committed)
└── private/           # private build output, e.g. question previews
```

See the [users' guide](https://decker-edu.github.io/decker/users-guide/decker-users-guide.html), sections *Creating a project*, *Working on a project*, *Meta Data*, *Configuration reference* and *Resources*.
