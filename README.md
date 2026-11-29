Serve with 

```python3 -m http.server```

and then access `http://localhost:8000`. 

## Authoring slides
Create slides in `slides/*.md` files. Within a `.md` file, separate slides with `---`. You can nest slides by separating them with `--` instead. 

Add speaker notes prefaced by "Note:" (see `intro.md`). 

To add images, two possible layouts (img left or img right). Add a comment stating the slide class as "img-left" or "img-right", then add title, image, text (in that order irrespective of slide type). 

To add fragments, use class fragment on the element (see `intro.md`). I use "fade-in-then-semi-out" to govern the fragment behaviour, but this is not needed. 

The `.vscode/` folder contains snippets to accelerate slide creation. Pressing Tab after writing "lay" will autocomplete the slide layout class for images. Tab after "fr" will make the fragment comment. 

To cite, add entries to `references.bib` and write `[@key]` (or `[@key1; @key2]`) in a slide. This shows as an APA 7 in-text citation, e.g. (Tversky & Kahneman, 1974), and a References slide listing all cited works is added at the end automatically. Unknown keys are left as typed and a warning appears in the browser console.
