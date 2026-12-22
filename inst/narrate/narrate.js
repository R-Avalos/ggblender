(function () {
  "use strict";

  var ctx = null;
  var state = {
    buffer: null, start: 0, end: 0, pos: 0,
    source: null, playing: false, startedAt: 0, from: 0,
    drag: null, peaks: null
  };
  var recorder = null;

  function $(id) { return document.getElementById(id); }
  function audioContext() {
    if (!ctx) { ctx = new (window.AudioContext || window.webkitAudioContext)(); }
    return ctx;
  }
  function status(text) { $("ggb-status").textContent = text || ""; }
  function currentBeat() {
    var checked = document.querySelector("input[name=beat]:checked");
    return checked ? parseInt(checked.value, 10) : 1;
  }

  // Mono 16-bit PCM WAV, base64 encoded, so R never needs to decode audio.
  function encodeWav(buffer) {
    var channels = buffer.numberOfChannels, length = buffer.length;
    var mono = new Float32Array(length);
    for (var c = 0; c < channels; c++) {
      var data = buffer.getChannelData(c);
      for (var i = 0; i < length; i++) { mono[i] += data[i] / channels; }
    }
    var bytes = new ArrayBuffer(44 + length * 2), view = new DataView(bytes);
    function text(offset, s) { for (var i = 0; i < s.length; i++) view.setUint8(offset + i, s.charCodeAt(i)); }
    text(0, "RIFF"); view.setUint32(4, 36 + length * 2, true); text(8, "WAVE");
    text(12, "fmt "); view.setUint32(16, 16, true); view.setUint16(20, 1, true);
    view.setUint16(22, 1, true); view.setUint32(24, buffer.sampleRate, true);
    view.setUint32(28, buffer.sampleRate * 2, true); view.setUint16(32, 2, true);
    view.setUint16(34, 16, true); text(36, "data"); view.setUint32(40, length * 2, true);
    for (var j = 0; j < length; j++) {
      var s = Math.max(-1, Math.min(1, mono[j]));
      view.setInt16(44 + j * 2, s < 0 ? s * 0x8000 : s * 0x7fff, true);
    }
    var binary = "", chunk = 0x8000, u8 = new Uint8Array(bytes);
    for (var k = 0; k < u8.length; k += chunk) {
      binary += String.fromCharCode.apply(null, u8.subarray(k, k + chunk));
    }
    return btoa(binary);
  }

  function upload(arrayBuffer, source) {
    return audioContext().decodeAudioData(arrayBuffer).then(function (decoded) {
      Shiny.setInputValue("upload", {
        beat: currentBeat(), source: source, data: encodeWav(decoded), nonce: Math.random()
      }, { priority: "event" });
      status("Uploaded " + decoded.duration.toFixed(2) + " s.");
    }).catch(function () {
      status("Couldn't decode that audio. Try a WAV or MP3 file.");
    });
  }

  function computePeaks(buffer, width) {
    var data = buffer.getChannelData(0), step = Math.max(1, Math.floor(data.length / width));
    var peaks = new Float32Array(width);
    for (var x = 0; x < width; x++) {
      var max = 0;
      for (var i = x * step; i < Math.min(data.length, (x + 1) * step); i++) {
        var v = Math.abs(data[i]); if (v > max) max = v;
      }
      peaks[x] = max;
    }
    return peaks;
  }

  function duration() { return state.buffer ? state.buffer.duration : 0; }
  function toX(t, w) { return duration() ? (t / duration()) * w : 0; }
  function toTime(x, w) { return Math.max(0, Math.min(duration(), (x / w) * duration())); }

  function draw() {
    var canvas = $("ggb-wave");
    if (!canvas) return;
    var w = canvas.width = canvas.clientWidth, h = canvas.height, g = canvas.getContext("2d");
    g.clearRect(0, 0, w, h);
    g.fillStyle = "#f4f4f4"; g.fillRect(0, 0, w, h);
    if (!state.buffer) {
      g.fillStyle = "#888"; g.fillText("No audio for this beat", 12, h / 2);
      $("ggb-time").textContent = "0.00 / 0.00 s";
      return;
    }
    if (!state.peaks || state.peaks.length !== w) state.peaks = computePeaks(state.buffer, w);
    var x0 = toX(state.start, w), x1 = toX(state.end, w);
    for (var x = 0; x < w; x++) {
      var amp = state.peaks[x] * (h / 2 - 4), inside = x >= x0 && x <= x1;
      g.fillStyle = inside ? "#2b7de9" : "#b8c4d4";
      g.fillRect(x, h / 2 - amp, 1, Math.max(1, amp * 2));
    }
    g.fillStyle = "rgba(0,0,0,0.12)";
    g.fillRect(0, 0, x0, h); g.fillRect(x1, 0, w - x1, h);
    g.fillStyle = "#e8590c";
    g.fillRect(x0 - 2, 0, 4, h); g.fillRect(x1 - 2, 0, 4, h);
    var pos = state.playing ? state.from + (audioContext().currentTime - state.startedAt) : state.pos;
    g.fillStyle = "#111"; g.fillRect(toX(pos, w) - 1, 0, 2, h);
    $("ggb-time").textContent = (pos - state.start).toFixed(2) + " / " +
      (state.end - state.start).toFixed(2) + " s (trimmed)";
  }

  function tick() {
    if (state.playing) {
      var pos = state.from + (audioContext().currentTime - state.startedAt);
      if (pos >= state.end) { stop(true); } else { state.pos = pos; }
    }
    draw();
    if (state.playing) requestAnimationFrame(tick);
  }

  function play() {
    if (!state.buffer) return;
    var c = audioContext();
    if (c.state === "suspended") c.resume();
    if (state.pos < state.start || state.pos >= state.end - 0.01) state.pos = state.start;
    var source = c.createBufferSource();
    source.buffer = state.buffer; source.connect(c.destination);
    source.start(0, state.pos, state.end - state.pos);
    state.source = source; state.from = state.pos; state.startedAt = c.currentTime;
    state.playing = true; $("ggb-play").textContent = "Pause";
    requestAnimationFrame(tick);
  }

  function stop(finished) {
    if (state.source) { try { state.source.stop(); } catch (e) {} state.source = null; }
    state.playing = false; $("ggb-play").textContent = "Play";
    if (finished) state.pos = state.start;
    draw();
  }

  function sendTrim() {
    Shiny.setInputValue("trim", {
      beat: currentBeat(), start: state.start, end: state.end, nonce: Math.random()
    }, { priority: "event" });
  }

  function load(message) {
    stop(false);
    state.buffer = null; state.peaks = null;
    if (!message.url) { draw(); return; }
    fetch(message.url).then(function (r) { return r.arrayBuffer(); })
      .then(function (bytes) { return audioContext().decodeAudioData(bytes); })
      .then(function (decoded) {
        state.buffer = decoded;
        state.start = message.start || 0;
        state.end = message.end || decoded.duration;
        state.pos = state.start;
        draw();
      }).catch(function () { status("Couldn't load this beat's audio."); draw(); });
  }

  var mic = { stream: null, source: null, analyser: null, frame: null, peak: 0 };

  function micConstraints() {
    var id = $("ggb-device").value;
    // XLR mics want a clean signal: browser echo cancellation, noise
    // suppression, and auto-gain would pump the level and clip words.
    var audio = {
      echoCancellation: false, noiseSuppression: false, autoGainControl: false,
      channelCount: { ideal: 1 }
    };
    if (id) audio.deviceId = { exact: id };
    return { audio: audio };
  }

  function listDevices() {
    if (!navigator.mediaDevices || !navigator.mediaDevices.enumerateDevices) return Promise.resolve();
    return navigator.mediaDevices.enumerateDevices().then(function (devices) {
      var select = $("ggb-device"), saved = localStorage.getItem("ggb-mic") || select.value;
      select.innerHTML = "";
      select.appendChild(new Option("System default input", ""));
      devices.filter(function (d) { return d.kind === "audioinput" && d.deviceId !== "default" && d.deviceId !== "communications"; })
        .forEach(function (d, i) {
          select.appendChild(new Option(d.label || "Microphone " + (i + 1), d.deviceId));
        });
      if (Array.prototype.some.call(select.options, function (o) { return o.value === saved; })) select.value = saved;
    });
  }

  function drawMeter() {
    var bar = $("ggb-meter-bar");
    if (!mic.analyser) { bar.style.width = "0%"; return; }
    var data = new Float32Array(mic.analyser.fftSize);
    mic.analyser.getFloatTimeDomainData(data);
    var peak = 0;
    for (var i = 0; i < data.length; i++) { var v = Math.abs(data[i]); if (v > peak) peak = v; }
    mic.peak = Math.max(peak, mic.peak * 0.95);
    bar.style.width = Math.min(100, mic.peak * 100) + "%";
    bar.className = mic.peak > 0.98 ? "clip" : mic.peak > 0.7 ? "hot" : "";
    mic.frame = requestAnimationFrame(drawMeter);
  }

  function closeMic() {
    if (mic.frame) cancelAnimationFrame(mic.frame);
    if (mic.source) mic.source.disconnect();
    if (mic.stream) mic.stream.getTracks().forEach(function (t) { t.stop(); });
    mic.stream = mic.source = mic.analyser = mic.frame = null; mic.peak = 0;
    drawMeter(); $("ggb-test").textContent = "Test level";
  }

  function openMic() {
    if (mic.stream) return Promise.resolve(mic.stream);
    if (!navigator.mediaDevices || !navigator.mediaDevices.getUserMedia) {
      status("Microphone access needs a browser window on localhost. Run narrate() with viewer = \"browser\".");
      return Promise.reject(new Error("no mediaDevices"));
    }
    return navigator.mediaDevices.getUserMedia(micConstraints()).then(function (stream) {
      var c = audioContext();
      mic.stream = stream; mic.source = c.createMediaStreamSource(stream);
      mic.analyser = c.createAnalyser(); mic.source.connect(mic.analyser);
      drawMeter(); listDevices();
      var label = stream.getAudioTracks()[0].label;
      status("Using: " + label);
      return stream;
    }, function () {
      status("Microphone blocked. Allow access in your browser, or run narrate() with viewer = \"browser\".");
      throw new Error("blocked");
    });
  }

  function startRecording() {
    openMic().then(function (stream) {
      var chunks = [];
      recorder = new MediaRecorder(stream);
      recorder.ondataavailable = function (e) { if (e.data.size) chunks.push(e.data); };
      recorder.onstop = function () {
        var type = recorder.mimeType;
        closeMic();
        new Blob(chunks, { type: type }).arrayBuffer().then(function (bytes) {
          return upload(bytes, "recorded");
        });
        recorder = null;
      };
      recorder.start();
      $("ggb-record").textContent = "Stop";
      status("Recording from " + stream.getAudioTracks()[0].label + "... read the script, then click Stop.");
    }).catch(function () {});
  }

  function init() {
    $("ggb-record").addEventListener("click", function () {
      if (recorder) { recorder.stop(); $("ggb-record").textContent = "Record"; }
      else { stop(false); startRecording(); }
    });
    $("ggb-test").addEventListener("click", function () {
      if (mic.stream && !recorder) { closeMic(); status(""); }
      else if (!mic.stream) { openMic().then(function () { $("ggb-test").textContent = "Stop test"; }).catch(function () {}); }
    });
    $("ggb-device").addEventListener("change", function () {
      localStorage.setItem("ggb-mic", $("ggb-device").value);
      if (mic.stream && !recorder) {
        closeMic();
        openMic().then(function () { $("ggb-test").textContent = "Stop test"; }).catch(function () {});
      }
    });
    listDevices();
    $("ggb-import").addEventListener("change", function (e) {
      var file = e.target.files[0];
      if (!file) return;
      file.arrayBuffer().then(function (bytes) { return upload(bytes, "imported"); });
      e.target.value = "";
    });
    $("ggb-play").addEventListener("click", function () { state.playing ? stop(false) : play(); });

    var canvas = $("ggb-wave");
    function xOf(e) { return e.clientX - canvas.getBoundingClientRect().left; }
    canvas.addEventListener("pointerdown", function (e) {
      if (!state.buffer) return;
      var w = canvas.clientWidth, x = xOf(e);
      var nearStart = Math.abs(x - toX(state.start, w)), nearEnd = Math.abs(x - toX(state.end, w));
      if (Math.min(nearStart, nearEnd) < 10) { state.drag = nearStart <= nearEnd ? "start" : "end"; }
      else { state.drag = "seek"; state.pos = Math.max(state.start, Math.min(state.end, toTime(x, w))); if (state.playing) { stop(false); play(); } }
      canvas.setPointerCapture(e.pointerId); draw();
    });
    canvas.addEventListener("pointermove", function (e) {
      if (!state.drag) return;
      var w = canvas.clientWidth, t = toTime(xOf(e), w);
      if (state.drag === "start") state.start = Math.min(t, state.end - 0.05);
      else if (state.drag === "end") state.end = Math.max(t, state.start + 0.05);
      else { state.pos = Math.max(state.start, Math.min(state.end, t)); if (state.playing) { stop(false); play(); } }
      if (state.drag !== "seek") state.pos = Math.max(state.start, Math.min(state.end, state.pos));
      draw();
    });
    canvas.addEventListener("pointerup", function () {
      if (state.drag === "start" || state.drag === "end") sendTrim();
      state.drag = null;
    });
    window.addEventListener("resize", function () { state.peaks = null; draw(); });
    draw();
  }

  document.addEventListener("DOMContentLoaded", init);
  // Register before the first server message, which can arrive on connect.
  if (window.Shiny) {
    Shiny.addCustomMessageHandler("ggb-load", load);
  } else {
    window.jQuery(document).on("shiny:connected", function () {
      Shiny.addCustomMessageHandler("ggb-load", load);
    });
  }
})();
