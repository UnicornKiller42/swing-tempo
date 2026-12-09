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
- **Swing with your phone, see it on the laptop:** on the laptop press
  `[ SWING WITH YOUR PHONE ]`. It shows a QR code.
  1. Scan it with the phone's normal camera and open the link.
  2. The phone shows a reply code. Hold it up to the laptop's camera
     (`[ SCAN THE PHONE'S CODE ]`), or copy it and paste it on the laptop.
  3. On the phone tap `[ TAP TO ALLOW MOTION AND START ]` (iPhones ask for
     motion access here), hold it like a club grip and swing.

  The laptop then shows the tempo, the live result and the session history
  exactly as in the phone mode above, measured from the phone. Both devices
  should be on the same Wi-Fi network.

Nothing leaves your device. No sign-up, no tracking. In the phone mode,
motion data only goes directly between your two devices: there is no server,
the page only swaps one short code each way to start the link.

## How it reads a swing

The phone reports how fast it is turning. The page takes the axis that turned
fastest, finds where the turn reverses (the top of the swing) and where the
downswing is fastest (the hit), and walks back from the top to where the
backswing began. Tempo is backswing time divided by downswing time.

## How the phone link works

The laptop makes a direct browser-to-browser link (a WebRTC data channel) and
packs its half of the handshake into a short code, shown as a QR code. The
phone answers with its own short code, shown as a QR code or text to copy. No
server or relay is used, and no addresses of public servers are contacted, so
the link works between devices that can reach each other on the same network.
The phone sends its raw turning speeds about 60 times a second; the swing is
read on the laptop by the same code as in the local mode.

`link.js` holds the browser glue (QR codes, camera, the link, code packing);
the app itself stays in Elm.

## Third-party code

- QR codes are drawn with [qrcode-generator](https://github.com/kazuhikoarase/qrcode-generator)
  by Kazuhiko Arase (MIT), in `vendor/qrcode.js`.
- QR codes are read with [jsQR](https://github.com/cozmo/jsQR)
  (Apache 2.0, see `vendor/jsQR.LICENSE`), in `vendor/jsQR.js`.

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
