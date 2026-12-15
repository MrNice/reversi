# Reversi in ClojureScript, revived

Reversi against a greedy computer, written in 2015 as part of a job application.
Original: https://github.com/MrNice/reversi (Leiningen, Reagent 0.5, Heroku)

Play: https://pixelicious.com/reversi/

## What changed in the 2026 revival

- Builds with ClojureScript 1.12 and core.async 1.6 from Maven Central, advanced compilation, one 200 KB app.js. No Leiningen, Figwheel or Clojure server.
- Reagent 0.5 / React 0.13 replaced by `cljs/reversi/dom.cljs`, a small hiccup-to-DOM renderer, so the view code is unchanged. storage-atom replaced by a localStorage atom in the same file.
- Blocking `alert`s replaced by a status line under the board. Draws are reported as draws. Passing is announced.
- Debug (coordinate tooltips) is off by default. The board scales down on narrow phones.
- There was no music to remove.
- Game logic and AI unchanged.

## Build, run, deploy

    ./build.sh             # Java + Maven
    npx wrangler dev       # local
    npx wrangler deploy    # pixelicious.com/reversi* route + workers.dev
