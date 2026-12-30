# portrait-source-check (Racket)

Zero-dependency Racket library and Scribble documentation for inspecting binary portrait image headers (PNG, JPEG, WebP, GIF) and validating public visual-search destination URLs.

Maintained by the [Face Lookup](https://facelookup.net/) team. All utilities run locally on binary header bytes and URL syntax only; visual similarity scores never confirm identity.

## Installation

```sh
raco pkg install portrait-source-check
```

## Running Tests & Building Docs

```sh
raco test main.rkt
raco scribble --html scribblings/portrait-source-check.scrbl
```

## License

MIT — see [LICENSE](LICENSE).
