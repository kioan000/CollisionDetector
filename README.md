# Collision Detector

A smart tool that helps you track DOM element collisions in Elm and trigger updates in model and side effects.

- This is not a whole Collision Engine. You need to implement you own logic to determine when to process collision checking
- Actually is able to calculate only Box type collisions. Circle and Polygon shapes is yet to come
- It's not optimized with proximity logic yet. It simply iterates all over the whole tracked elements list

## Project layout

- `src/`: the library, an Elm package (`kioan000/collision-detector`) that exposes `CollisionDetector`, `Collidable`, `Collidable.BoundingBox` and `Collidable.Point`.
- `example/`: a demo application with its own `elm.json`. It reads the library from `../src`, and webpack builds it with [`@elm-toolkit/webpack-elm-loader`](https://github.com/kioan000/elm-toolkit/tree/main/workspaces/webpack-elm-loader).
- `review/`: the elm-review configuration.

## Development

Requires Node 24 and npm 11.

```sh
npm install
npm run demo           # dev server on http://localhost:8080 with hot reloading
npm run build          # compile the library
npm run build:example  # production build of the demo in example/dist
npm run format:check   # elm-format
npm run review         # elm-review
```

The demo checks for collisions when you scroll the column in the page, and the "Enable debug view" checkbox draws the bounding boxes the detector tracks.
