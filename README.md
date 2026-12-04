Serve with

```python3 -m http.server```

and then access `http://localhost:8000`. The URL keeps the slide number (`#/5`), so reloading stays on the slide you are editing.

## Authoring slides
Create slides in `slides/*.md` files and list each file in `index.html`. Within a `.md` file, separate slides with `---`. You can nest slides vertically by separating them with `--` instead.

Add speaker notes prefaced by "Note:" (see `01-intro.md`); press S for speaker view.

To add fragments, put `<!-- .element: class="fragment" -->` after the element (see `01-intro.md`). I use "fade-in-then-semi-out" to govern the fragment behaviour, but this is not needed. A fragment comment at the start or the end of a list item or paragraph reveals the whole item, even if it contains bold, italics or links (`- **Point** two <!-- .element: class="fragment" -->` or `- <!-- .element: class="fragment" --> **Point** two`). To reveal a single word instead, write it in HTML: `<strong class="fragment">word</strong>`.

## Layouts
A slide's layout is set by its class, given in a comment at the top of the slide. `slides/03-layouts.md` has one example of each.

```markdown
<!-- .slide: class="img-right" -->
```

| Class | Layout | Markdown after the class comment |
|---|---|---|
| *(none)* | Title at the top, content below | `## Title`, then content |
| `title` | Cover or closing slide, vertically centred | `# Title`, then subtitle / author / date paragraphs |
| `section` | Section divider on an accent background | `# Section name`, optional line below |
| `img-right` / `img-left` | Text column plus image column, text centred against the image | `## Title`, `![alt](img)`, then text. Leave the image out to keep the text at the same width as on image slides |
| `cols` | Two columns | `## Title`, column 1, `<!-- col -->`, column 2 |
| `three-col` | Three columns | as `cols`, with two `<!-- col -->` markers |
| `wide-left` / `wide-right` | Two columns, 2:1 / 1:2 | as `cols` |
| `figure` | One image filling the slide under the title | `## Title`, `![alt](img)`, optional `*Caption*` paragraph |
| `statement` | One big centred sentence | a single paragraph |
| `quote` | Large quotation with attribution | `> quote`, then an `Author, Year` paragraph |
| `small` | Smaller text, for dense slides | combine with others: `class="cols small"` |

Notes:
- Put `<!-- col -->` on its own line with a blank line above and below. Columns appear in the order written.
- In `img-left`/`img-right` slides without `<!-- col -->`, the first image-only paragraph becomes the image column, wherever it is in the markdown.
- Sequential reveal of images: to step through images while a list grows, write one slide per step as vertical slides (`--`) with the same layout class and the same title. Text and image then stay in the same place on every step, where they will be on the last one, rather than re-centring as the list grows. See "Sequential Reveal of Images" in `03-layouts.md`. Works for every column layout. The title must be exactly the same on every step: a slide with a different title (even one extra character) starts a new sequence. If the images differ in size, the image column is as tall as the tallest one and smaller images are centred in it.
- Full-bleed background image (built into reveal.js): `<!-- .slide: data-background-image="images/photo.jpg" data-background-size="cover" -->`.
- Always write alt text in `![alt text](...)`.

The `.vscode/` folder contains snippets. Press Tab after typing:
- `lay` to pick a layout class;
- `col` for a column break;
- `bg` for a background image;
- `fr` for a fragment.

## Look and feel
The footer (bottom left) is set in `index.html`: edit the text in `<div class="footer">`, or delete that line to have no footer. It is hidden on `title` and `section` slides and in PDF export.

The bottom of the screen is kept empty, because people at the back often can't see it. The footer, slide number and arrows sit above this empty band, and slide content stops above the footer. Change the sizes with `--safe-top`, `--safe-bottom` and `--safe-side` in `style.css`, in slide pixels. Slides are 16:9 (1280×720, set in `index.html`), so they fill a 16:9 screen edge to edge. On screens of another shape, the slide is scaled to fit and centred, which leaves empty bands on two sides.

Colours, heading sizes and fonts are CSS variables at the top of `style.css`. `palette.txt` explains which colour to use for what (including charts). Bold text is the accent colour. Keep the accent for bold or large text, because it is too light for regular-weight body text.

## Maths
Write LaTeX between dollar signs, typeset with [KaTeX](https://katex.org/docs/supported). See the "Maths" slide in `02-content.md`.
- Inline: `$\kappa$`, `$x_i^2$`.
- Display (centred, on its own line): `$$ ... $$`, either on one line or with `$$` on lines of their own around a multi-line equation such as `\begin{aligned} ... \end{aligned}`.

Write the TeX exactly as in LaTeX: markdown does not touch it, so `\\`, `\{`, `*` and `_` need no escaping. A `$` followed by a space, or a closing `$` followed by a digit, is a plain dollar ("costs $5 and $10"); otherwise write `\$` for a dollar sign. A TeX mistake shows in red on the slide; hover over it for the error. Maths in code blocks is left as typed.

Fragments work as for any other text: put `<!-- .element: class="fragment" -->` at the end (or start) of the line, or on the line right after a `$$ ... $$` block. Inside an HTML block such as `<div class="fragment">`, leave a blank line after the opening tag and before the closing one, or the maths (like any markdown there) is left as typed.

## Citations
To cite, add entries to `references.bib` and write `[@key]` (or `[@key1; @key2]`) in a slide. This shows as an APA 7 in-text citation, e.g. (Tversky & Kahneman, 1974), and a References slide listing all cited works is added at the end automatically. Unknown keys are left as typed and a warning appears in the browser console.

## Drawing on slides (chalkboard)
The [chalkboard plugin](https://github.com/rajgoel/reveal.js-plugins/tree/master/chalkboard) lets you draw during the talk:
- `C`: draw on the current slide (press again to stop). Drawings stay with that slide.
- `B`: open a blank whiteboard over the slide (press again to close). Use the arrows on the right for more boards.
- Left mouse button draws, right button erases. Pick a colour from the palette on the left, or cycle with `X` / `Y`.
- `Del` clears the current drawing; `Backspace` clears all drawings; `D` downloads them.

`B` replaces reveal's usual "black screen" key; `.` still blacks out the screen. Drawings stay with their slide while the page is open but are not saved: reloading the page clears them, and they are not in PDF export. To keep them, see the `storage` comment in `index.html`. Set `theme: 'chalkboard'` in `index.html` for a dark board.

## PDF export
Open `http://localhost:8000/?print-pdf` in Chrome or Chromium and print to PDF (Layout: landscape, Margins: none, Background graphics: on).

## Presenting offline
reveal.js, the chalkboard plugin, citation-js and KaTeX load from a CDN, which needs an internet connection. Run `./vendor.sh` (needs npm) to download them into `lib/` and point `index.html` at the local copies.
