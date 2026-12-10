# Collision Detector

[Live demo](https://kioan000.github.io/CollisionDetector/)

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

The demo has five examples, each with its own detector:

- Orbits: planets and comets moved by CSS animations, checked on every animation frame.
- Drag & drop: a card that lights up the tray under it and is filed there when you drop it.
- Meteor shower: a small game where the ship loses a life when it touches a meteor.
- Scroll sensor: a fixed line that highlights the chapter under it, checked on scroll events with `tickEvent`.
- Drive: a car that follows the middle of the view down a long road, reverses with its lights on, and parks; its collisions with the view, the start line and a curb decide when it moves, checked on scroll events with `tickEvent`.

Each example has its own address, so you can link to it: add `#orbits`, `#drag`, `#meteors`, `#scroll` or `#drive` to the demo URL.

The "Bounding boxes" switch in the header draws the boxes the detector tracks.
