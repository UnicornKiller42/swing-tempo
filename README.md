# Swing Tempo

See your golf swing tempo in the browser: how long the backswing takes
compared with the downswing. Good golfers swing close to 3:1.

- **On a phone:** open the page, tap `[ TAP TO START SWINGING ]`, hold the
  phone firmly like a club grip and swing slowly back and through. After each
  swing the page shows the backswing and downswing times, the ratio, and a
  short read of how close it is to 3:1. Clear the space around you.
- **Session history:** every swing that gets a tempo, your own or an
  example, goes into the session history under the last swing: the last 10
  swings newest first, a small chart from oldest to newest with the 3:1 line
  marked, the average, and how many were on tempo (2.6:1 to 3.4:1).
  `[ clear ]` empties it. It is kept in the page only and is gone on reload.
- **On a laptop:** a laptop cannot feel a swing, so the page plays example
  swings instead. Press `1`, `2` or `3` (or click them) to play a smooth,
  rushed or slow swing.

Nothing leaves your device. No sign-up, no tracking.

## How it reads a swing

The phone reports how fast it is turning. The page takes the axis that turned
fastest, finds where the turn reverses (the top of the swing) and where the
downswing is fastest (the hit), and walks back from the top to where the
backswing began. Tempo is backswing time divided by downswing time.

## Build

Written in [Elm](https://elm-lang.org) 0.19.1. The compiled `main.js` is
committed, so `index.html` runs as is from any static host.

```
elm make src/Main.elm --optimize --output=main.js
```

Tests for the tempo math:

```
cd tests
elm make TempoTest.elm --output=/tmp/tempo-test.js
node run.js /tmp/tempo-test.js
```
