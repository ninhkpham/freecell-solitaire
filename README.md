<img src="assets/icon.svg" width="64" height="64" alt="">

# FreeCell

[Play it here.](https://ninhkpham.github.io/freecell-solitaire/)

FreeCell Solitaire in PureScript and Halogen, with numbered Windows deals,
undo/redo, solver-backed hints, a Solve button, a timer and a win/loss history.

```sh
npm install
npm start      # build, then serve at http://localhost:8000
npm test       # rules, saving, statistics and solver tests
npm run build  # static site in dist/
```

Press `?` in the game for the rules and keyboard shortcuts.

- `src/FreeCell`: the game itself, independent of the page (except `Storage`)
- `src/UI`: the Halogen interface
- `src/Worker.purs`: runs the solver in the background

The game and history are kept in the browser's `localStorage`.

Pushing to `main` runs the tests, then updates the site if they pass.

Card artwork by [Adrian Kennard](https://www.me.uk/cards/), released under CC0.

Created in [T3 Code](https://t3.codes).
