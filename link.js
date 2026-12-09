// Phone-as-sensor glue. The app logic lives in Elm; this file only does the
// browser parts Elm cannot: the QR codes, the camera, and the direct
// device-to-device link (WebRTC data channel). No server is involved: the two
// devices swap one short code each (an invite and a reply), by QR code or by
// copy and paste, and then talk straight to each other.
"use strict";

(function () {
  var app = null;
  var phoneRole = location.hash.indexOf("#phone=") === 0; // this page was opened from a code
  var pc = null, ch = null;          // the link
  var lastInvite = "", lastReply = ""; // text the copy buttons hand out
  var camStream = null, camTimer = 0, linkTimer = 0;
  var buffer = [], flushTimer = 0, wakeLock = null;

  function emit(kind, text) { app.ports.pairIn.send({ kind: kind, text: text || "" }); }

  // ---------- small helpers ----------

  function b64url(bytes) {
    var s = "";
    for (var i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
    return btoa(s).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
  }
  function unb64url(text) {
    var s = atob(text.replace(/-/g, "+").replace(/_/g, "/"));
    var out = new Uint8Array(s.length);
    for (var i = 0; i < s.length; i++) out[i] = s.charCodeAt(i);
    return out;
  }
  function hex(bytes) { return Array.prototype.map.call(bytes, function (b) { return (b < 16 ? "0" : "") + b.toString(16); }).join(""); }
  function unhex(h) {
    if (h.length % 2 || /[^0-9a-f]/i.test(h)) return null;
    var out = new Uint8Array(h.length / 2);
    for (var i = 0; i < out.length; i++) out[i] = parseInt(h.substr(i * 2, 2), 16);
    return out;
  }
  async function squeeze(bytes, mode) {
    var stream = new Blob([bytes]).stream().pipeThrough(
      mode === "in" ? new CompressionStream("deflate-raw") : new DecompressionStream("deflate-raw"));
    return new Uint8Array(await new Response(stream).arrayBuffer());
  }

  // ---------- codes: shrink a connection description into a short string ----------
  // A browser describes a link as a long text block (SDP). For a link that only
  // carries data, almost all of it is fixed, so a code only keeps the parts that
  // change: the login pair (ufrag and pwd), the fingerprint of the encryption
  // key, the role, and the addresses where the device can be reached.
  //
  // Code layout (then base64url, after the prefix "1"):
  //   byte 0      'o' invite or 'a' reply
  //   byte 1      setup role: 0 actpass, 1 active, 2 passive
  //   ufrag, pwd  one length byte each, then the text
  //   32 bytes    sha-256 fingerprint
  //   per address: kind byte, address bytes, 2 byte port
  //     kind low bits: 1 IPv4 (4 bytes), 2 IPv6 (16), 3 name.local (16 byte id)
  //     kind bit 4:    set for an address seen from the internet (srflx)
  // Codes starting with "0" carry the browser's full text, squeezed, for the
  // rare description the short form cannot hold.

  var SETUPS = ["actpass", "active", "passive"];

  function parseIPv4(s) {
    var m = /^(\d{1,3})\.(\d{1,3})\.(\d{1,3})\.(\d{1,3})$/.exec(s);
    if (!m) return null;
    var out = new Uint8Array(4);
    for (var i = 0; i < 4; i++) { var n = +m[i + 1]; if (n > 255) return null; out[i] = n; }
    return out;
  }
  function parseIPv6(s) {
    if (!/^[0-9a-f:.]+$/i.test(s) || s.indexOf(":") < 0) return null;
    var tail, parts = s.split("::");
    if (parts.length > 2) return null;
    function groups(str) {
      if (str === "") return [];
      var g = str.split(":"), out = [];
      for (var i = 0; i < g.length; i++) {
        if (g[i].indexOf(".") >= 0) {
          var v4 = parseIPv4(g[i]);
          if (!v4 || i !== g.length - 1) return null;
          out.push(v4[0] * 256 + v4[1], v4[2] * 256 + v4[3]);
        } else {
          if (!/^[0-9a-f]{1,4}$/i.test(g[i])) return null;
          out.push(parseInt(g[i], 16));
        }
      }
      return out;
    }
    var head = groups(parts[0]);
    tail = parts.length === 2 ? groups(parts[1]) : [];
    if (!head || !tail) return null;
    var all;
    if (parts.length === 2) {
      var gap = 8 - head.length - tail.length;
      if (gap < 1) return null;
      all = head.concat(new Array(gap).fill(0), tail);
    } else {
      all = head;
    }
    if (all.length !== 8) return null;
    var out = new Uint8Array(16);
    for (var i = 0; i < 8; i++) { out[i * 2] = all[i] >> 8; out[i * 2 + 1] = all[i] & 255; }
    return out;
  }
  function parseLocalName(s) {
    if (!/\.local$/.test(s)) return null;
    var b = unhex(s.slice(0, -6).replace(/-/g, ""));
    return b && b.length === 16 ? b : null;
  }
  function localName(b) {
    var h = hex(b);
    return h.slice(0, 8) + "-" + h.slice(8, 12) + "-" + h.slice(12, 16) + "-" + h.slice(16, 20) + "-" + h.slice(20) + ".local";
  }
  function ipv6Text(b) {
    var g = [];
    for (var i = 0; i < 16; i += 2) g.push(((b[i] << 8) | b[i + 1]).toString(16));
    return g.join(":");
  }
  // One candidate line -> bytes, or null when it cannot be held.
  function packCandidate(c) {
    var f = c.trim().split(/\s+/);
    if (f.length < 8 || f[1] !== "1" || f[2].toLowerCase() !== "udp" || f[6] !== "typ") return null;
    var kind = 0;
    if (f[7] === "srflx") kind = 0x10; else if (f[7] !== "host") return null;
    var port = +f[5];
    if (!(port > 0 && port < 65536)) return null;
    var addr, v4 = parseIPv4(f[4]), v6 = v4 ? null : parseIPv6(f[4]), name;
    if (v4) { kind |= 1; addr = v4; }
    else if (v6) {
      var mapped = v6.slice(0, 10).every(function (x) { return x === 0; }) && v6[10] === 255 && v6[11] === 255;
      if (mapped) { kind |= 1; addr = v6.slice(12); } else { kind |= 2; addr = v6; }
    } else if ((name = parseLocalName(f[4]))) { kind |= 3; addr = name; }
    else return null;
    var out = new Uint8Array(1 + addr.length + 2);
    out[0] = kind; out.set(addr, 1);
    out[out.length - 2] = port >> 8; out[out.length - 1] = port & 255;
    return out;
  }
  // Returns the short code, or "" when the description does not fit the short form.
  function pack(type, sdp) {
    var ufrag = "", pwd = "", setup = "", fp = null, cands = [], bad = false;
    sdp.split("\n").forEach(function (raw) {
      var line = raw.trim(), m;
      if (line.indexOf("a=ice-ufrag:") === 0) ufrag = line.slice(12);
      else if (line.indexOf("a=ice-pwd:") === 0) pwd = line.slice(10);
      else if (line.indexOf("a=setup:") === 0) setup = line.slice(8);
      else if (line.indexOf("a=fingerprint:") === 0) {
        var p = line.slice(14).split(/\s+/);
        var b = p.length === 2 && p[0].toLowerCase() === "sha-256" ? unhex(p[1].replace(/:/g, "")) : null;
        if (b && b.length === 32) fp = b; else bad = true;
      } else if (line.indexOf("a=candidate:") === 0) {
        var c = packCandidate(line.slice(12));
        if (c) cands.push(c); else if (!/ tcp /i.test(line)) bad = true;
      } else if (line.indexOf("m=") === 0 && line.indexOf("webrtc-datachannel") < 0) bad = true;
    });
    var role = SETUPS.indexOf(setup);
    if (bad || !ufrag || !pwd || !fp || role < 0 || ufrag.length > 255 || pwd.length > 255) return "";
    if (type !== "offer" && type !== "answer") return "";
    var enc = new TextEncoder(), u = enc.encode(ufrag), w = enc.encode(pwd);
    var size = 3 + u.length + 1 + w.length + 32;
    cands.forEach(function (c) { size += c.length; });
    var out = new Uint8Array(size), p = 0;
    out[p++] = type === "offer" ? 111 : 97; out[p++] = role;
    out[p++] = u.length; out.set(u, p); p += u.length;
    out[p++] = w.length; out.set(w, p); p += w.length;
    out.set(fp, p); p += 32;
    cands.forEach(function (c) { out.set(c, p); p += c.length; });
    return "1" + b64url(out);
  }
  function unpack(code) {
    var b;
    try { b = unb64url(code.slice(1)); } catch (_) { throw new Error("the code is damaged"); }
    var cut = new Error("the code is cut off");
    if (b.length < 3) throw cut;
    var type = b[0] === 111 ? "offer" : b[0] === 97 ? "answer" : null;
    if (!type) throw new Error("unknown code type");
    if (b[1] >= SETUPS.length) throw new Error("unknown role");
    var p = 2, dec = new TextDecoder();
    function str() {
      if (p >= b.length || p + 1 + b[p] > b.length) throw cut;
      var s = dec.decode(b.subarray(p + 1, p + 1 + b[p])); p += 1 + b[p]; return s;
    }
    var ufrag = str(), pwd = str();
    if (p + 32 > b.length) throw cut;
    var fp = hex(b.subarray(p, p + 32)).toUpperCase().match(/../g).join(":");
    p += 32;
    var cands = [];
    for (var n = 0; p < b.length; n++) {
      var k = b[p++], what = k & 15, len = what === 1 ? 4 : (what === 2 || what === 3) ? 16 : 0;
      if (!len || p + len + 2 > b.length) throw cut;
      var raw = b.subarray(p, p + len); p += len;
      var port = (b[p] << 8) | b[p + 1]; p += 2;
      var addr = what === 1 ? Array.prototype.join.call(raw, ".") : what === 2 ? ipv6Text(raw) : localName(raw);
      var srflx = (k & 0x10) !== 0, pref = srflx ? 100 : 126;
      var prio = pref * 16777216 + (65535 - n) * 256 + 255;
      cands.push("a=candidate:" + (n + 1) + " 1 udp " + prio + " " + addr + " " + port + " typ " + (srflx ? "srflx raddr 0.0.0.0 rport 0" : "host"));
    }
    var lines = ["v=0", "o=- 1 2 IN IP4 127.0.0.1", "s=-", "t=0 0", "a=group:BUNDLE 0", "a=msid-semantic: WMS",
      "m=application 9 UDP/DTLS/SCTP webrtc-datachannel", "c=IN IP4 0.0.0.0"]
      .concat(cands, ["a=end-of-candidates", "a=ice-ufrag:" + ufrag, "a=ice-pwd:" + pwd, "a=fingerprint:sha-256 " + fp,
        "a=setup:" + SETUPS[b[1]], "a=mid:0", "a=sctp-port:5000", "a=max-message-size:262144"]);
    return { type: type, sdp: lines.join("\r\n") + "\r\n" };
  }
  function trimSdp(sdp) {
    return sdp.split(/\r?\n/).filter(function (l) {
      return l && !/^a=candidate:.* tcp /i.test(l) && !/^a=extmap-allow-mixed/.test(l);
    }).join("\r\n") + "\r\n";
  }
  async function packDesc(desc) {
    var short = pack(desc.type, desc.sdp);
    if (short) return short;
    var text = (desc.type === "offer" ? "o" : "a") + trimSdp(desc.sdp);
    return "0" + b64url(await squeeze(new TextEncoder().encode(text), "in"));
  }
  async function unpackDesc(code) {
    code = code.trim();
    var at = code.indexOf("#phone=");
    if (at >= 0) code = code.slice(at + 7);
    code = code.replace(/[^A-Za-z0-9_-]/g, "");
    if (code[0] === "1") return unpack(code);
    if (code[0] !== "0") throw new Error("this is not a Swing Tempo code");
    var text = new TextDecoder().decode(await squeeze(unb64url(code.slice(1)), "out"));
    return { type: text[0] === "o" ? "offer" : "answer", sdp: text.slice(1) };
  }
  function waitForAddresses(conn) {
    return new Promise(function (resolve) {
      if (conn.iceGatheringState === "complete") return resolve();
      var t = setTimeout(resolve, 4000);
      conn.addEventListener("icegatheringstatechange", function () {
        if (conn.iceGatheringState === "complete") { clearTimeout(t); resolve(); }
      });
    });
  }

  // ---------- QR drawing and reading ----------

  function drawQr(id, text) {
    var tries = 0;
    (function go() {
      var canvas = document.getElementById(id);
      if (!canvas) { if (tries++ < 120) requestAnimationFrame(go); return; }
      var qr = qrcode(0, "L");
      qr.addData(text);
      qr.make();
      var n = qr.getModuleCount(), quiet = 4, total = n + quiet * 2;
      var scale = Math.max(2, Math.floor(600 / total));
      canvas.width = canvas.height = total * scale;
      var g = canvas.getContext("2d");
      g.fillStyle = "#fff"; g.fillRect(0, 0, canvas.width, canvas.height);
      g.fillStyle = "#000";
      for (var r = 0; r < n; r++) for (var c = 0; c < n; c++)
        if (qr.isDark(r, c)) g.fillRect((c + quiet) * scale, (r + quiet) * scale, scale, scale);
      canvas.dataset.text = text;
    })();
  }
  function loadScript(src) {
    return new Promise(function (resolve, reject) {
      if (window.jsQR) return resolve();
      var s = document.createElement("script");
      s.src = src; s.onload = resolve; s.onerror = function () { reject(new Error("could not load the code reader")); };
      document.head.appendChild(s);
    });
  }
  async function startCamera() {
    if (camStream) return;
    try {
      await loadScript("vendor/jsQR.js");
      camStream = await navigator.mediaDevices.getUserMedia({ video: { facingMode: "environment" } });
    } catch (err) { emit("scan-failed"); return; }
    var tries = 0;
    var v = await new Promise(function (resolve) {
      (function go() { var el = document.getElementById("scan-video"); if (el || tries++ > 120) resolve(el); else requestAnimationFrame(go); })();
    });
    if (!v) { stopCamera(); return; }
    v.srcObject = camStream;
    await v.play();
    emit("scan-on");
    var c = document.createElement("canvas"), g = c.getContext("2d", { willReadFrequently: true });
    (function look() {
      if (!camStream) return;
      if (v.videoWidth) {
        c.width = v.videoWidth; c.height = v.videoHeight;
        g.drawImage(v, 0, 0);
        var hit = jsQR(g.getImageData(0, 0, c.width, c.height).data, c.width, c.height);
        if (hit && hit.data) { acceptReply(hit.data); return; }
      }
      camTimer = setTimeout(look, 200);
    })();
  }
  function stopCamera() {
    clearTimeout(camTimer);
    if (camStream) camStream.getTracks().forEach(function (t) { t.stop(); });
    camStream = null;
    emit("scan-off");
  }

  // ---------- the link ----------

  function closeLink() {
    clearTimeout(linkTimer);
    if (camStream) stopCamera();
    try { if (ch) { ch.onclose = null; ch.close(); } } catch (_) {}
    try { if (pc) { pc.onconnectionstatechange = null; pc.close(); } } catch (_) {}
    pc = ch = null;
    clearInterval(flushTimer); flushTimer = 0; buffer = [];
  }
  function watch(conn) {
    conn.onconnectionstatechange = function () {
      if (conn !== pc) return;
      if (conn.connectionState === "failed") emit("failed", "The two devices could not reach each other. They need to be on the same Wi-Fi network.");
      else if (conn.connectionState === "disconnected" || conn.connectionState === "closed") emit("lost");
    };
  }

  // laptop: make the invite
  async function invite() {
    closeLink();
    if (!window.RTCPeerConnection || !window.CompressionStream) { emit("failed", "This browser cannot make a direct link to a phone."); return; }
    try {
      pc = new RTCPeerConnection({ iceServers: [] });
      var mine = pc;
      ch = pc.createDataChannel("swing");
      ch.onopen = function () {
        clearTimeout(linkTimer);
        if (camStream) stopCamera();
        emit("linked");
      };
      ch.onmessage = function (e) {
        var m;
        try { m = JSON.parse(e.data); } catch (_) { return; }
        if (m.t === "m" && Array.isArray(m.s)) {
          for (var i = 0; i < m.s.length; i++) {
            var s = m.s[i];
            app.ports.motion.send({ t: s[0], x: s[1], y: s[2], z: s[3] });
          }
        } else if (m.t === "s") emit("phone", String(m.s));
      };
      ch.onclose = function () { if (mine === pc) emit("lost"); };
      watch(pc);
      await pc.setLocalDescription(await pc.createOffer());
      await waitForAddresses(pc);
      lastInvite = location.href.split("#")[0].split("?")[0] + "#phone=" + await packDesc(pc.localDescription);
      drawQr("invite-qr", lastInvite);
      emit("ready");
    } catch (err) { emit("failed", "Could not prepare a code (" + err.message + ")."); }
  }

  // laptop: take the phone's reply
  async function acceptReply(text) {
    if (!pc) return;
    try {
      var desc = await unpackDesc(text);
      if (desc.type !== "answer") throw new Error("that is the invite, not the phone's reply");
      emit("linking");
      stopCamera();
      await pc.setRemoteDescription(desc);
      clearTimeout(linkTimer);
      linkTimer = setTimeout(function () {
        emit("failed", "The devices did not link in time. They need to be on the same Wi-Fi network. Try again.");
      }, 20000);
    } catch (err) { emit("bad-code", "That code did not work (" + err.message + "). Try again."); }
  }

  // phone: take the invite, make the reply
  async function joinFrom(hash) {
    try {
      if (!window.RTCPeerConnection || !window.CompressionStream) throw new Error("this browser cannot make a direct link");
      pc = new RTCPeerConnection({ iceServers: [] });
      var mine = pc;
      pc.ondatachannel = function (e) {
        ch = e.channel;
        ch.onopen = function () {
          clearTimeout(linkTimer);
          history.replaceState(null, "", location.pathname + location.search);
          emit("linked");
        };
        ch.onclose = function () { if (mine === pc) emit("lost"); };
      };
      watch(pc);
      await pc.setRemoteDescription(await unpackDesc(hash.slice(7)));
      await pc.setLocalDescription(await pc.createAnswer());
      await waitForAddresses(pc);
      lastReply = await packDesc(pc.localDescription);
      drawQr("reply-qr", lastReply);
      emit("ready", lastReply);
    } catch (err) { emit("failed", "This invite did not work (" + err.message + "). Open a fresh one from the computer."); }
  }

  async function copyText(text) {
    try { await navigator.clipboard.writeText(text); }
    catch (_) {
      var t = document.createElement("textarea"); t.value = text; document.body.appendChild(t);
      t.select(); document.execCommand("copy"); t.remove();
    }
  }

  // ---------- phone: send motion ----------

  function flush() {
    if (!buffer.length || !ch || ch.readyState !== "open") return;
    var out = buffer; buffer = [];
    ch.send(JSON.stringify({ t: "m", s: out }));
  }
  function sendStatus(text) {
    if (ch && ch.readyState === "open") ch.send(JSON.stringify({ t: "s", s: text }));
  }

  window.SwingLink = {
    // Called once with the Elm app.
    init: function (elmApp) {
      app = elmApp;
      app.ports.pairOut.subscribe(function (m) {
        if (m.cmd === "invite") invite();
        else if (m.cmd === "scan") startCamera();
        else if (m.cmd === "stop-scan") stopCamera();
        else if (m.cmd === "accept") acceptReply(m.text);
        else if (m.cmd === "copy-invite") copyText(lastInvite);
        else if (m.cmd === "copy-reply") copyText(lastReply);
        else if (m.cmd === "status") sendStatus(m.text);
        else if (m.cmd === "close") closeLink();
      });
      if (phoneRole) joinFrom(location.hash);
    },
    // Phone: one motion sample, sent on in small batches.
    sample: function (s) {
      if (!phoneRole || !ch || ch.readyState !== "open") return;
      buffer.push([Math.round(s.t * 10) / 10, Math.round(s.x * 10) / 10, Math.round(s.y * 10) / 10, Math.round(s.z * 10) / 10]);
      if (!flushTimer) flushTimer = setInterval(flush, 50);
    },
    // Phone: tell the laptop what happened with motion access.
    status: function (text) {
      if (!phoneRole) return;
      sendStatus(text);
      if (text === "on" && navigator.wakeLock && !wakeLock) {
        navigator.wakeLock.request("screen").then(function (l) { wakeLock = l; }, function () {});
      }
    },
    sensorRole: function () { return phoneRole; },
    // Exposed so the code format can be checked on its own.
    codes: { pack: pack, unpack: unpack, packDesc: packDesc, unpackDesc: unpackDesc }
  };
})();
