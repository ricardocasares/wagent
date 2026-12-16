import { Elm } from "./Main.elm";
import type { JsonValue } from "./Main.elm";

const darkQuery = window.matchMedia("(prefers-color-scheme: dark)");
const colorScheme = (prefersDark: boolean) => (prefersDark ? "Dark" : "Light");

// Every UTC offset change of the reader's time zone, latest first: step by day, then find the hour.
const hour = 3_600_000;
const offset = (at: number) => -new Date(at).getTimezoneOffset();
const eras: { start: number; offset: number }[] = [];
const first = Date.UTC(2009, 0);
for (let day = first; day < Date.now() + 366 * 24 * hour; day += 24 * hour) {
  if (offset(day) === offset(day + 24 * hour)) continue;
  let start = day;
  while (offset(start) === offset(day)) start += hour;
  eras.unshift({ start: start / 60_000, offset: offset(start) });
}

const app = Elm.Main.init({
  flags: {
    scheme: colorScheme(darkQuery.matches),
    seed: btoa(String.fromCharCode(...crypto.getRandomValues(new Uint8Array(64)))),
    now: Date.now(),
    zone: { offset: offset(first), eras },
  },
});

darkQuery.addEventListener("change", (event) => {
  app.ports.interopToElm.send({
    tag: "SystemColorSchemeChanged",
    scheme: colorScheme(event.matches),
  });
});

app.ports.interopFromElm.subscribe(async (msg) => {
  switch (msg.tag) {
    case "Fetch": {
      const { id, url, ...init } = msg.data;
      const controller = new AbortController();
      // Before the request, so Elm can abort while waiting for the response.
      app.ports.interopToElm.send({ tag: "FetchStarted", id, controller: controller as unknown as JsonValue });
      try {
        const response = await fetch(url, { ...init, signal: controller.signal });
        app.ports.interopToElm.send({ tag: "FetchResponse", id, status: response.status });
        const reader = response.body?.pipeThrough(new TextDecoderStream()).getReader();
        for (let chunk = await reader?.read(); chunk && !chunk.done; chunk = await reader?.read()) {
          app.ports.interopToElm.send({ tag: "FetchChunk", id, text: chunk.value });
        }
        app.ports.interopToElm.send({ tag: "FetchOk", id });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "FetchErr", id, error: String(error) });
      }
      break;
    }

    case "AbortFetch": {
      try {
        if (!(msg.data.controller instanceof AbortController)) throw new Error("not an AbortController");
        msg.data.controller.abort();
        app.ports.interopToElm.send({ tag: "FetchAbortOk" });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "FetchAbortErr", error: String(error) });
      }
      break;
    }

    case "DecodeMedia": {
      const url = URL.createObjectURL(new Blob([Uint8Array.from(atob(msg.data.data), (char) => char.charCodeAt(0))]));
      try {
        // A context at 16 kHz resamples what it decodes. A video may have no sound at all.
        const sound = await new OfflineAudioContext(1, 1, 16_000)
          .decodeAudioData(await (await fetch(url)).arrayBuffer())
          .catch((error) => {
            if (msg.data.video) return null;
            throw error;
          });
        const samples = new Float32Array(sound?.length ?? 0);
        for (let channel = 0; sound && channel < sound.numberOfChannels; channel++) {
          sound.getChannelData(channel).forEach((sample, index) => (samples[index] += sample / sound.numberOfChannels));
        }
        let audio: string | null = null;
        // Models make up words for silence.
        if (samples.some((sample) => Math.abs(sample) > 0.01)) {
          const wav = new DataView(new ArrayBuffer(44 + samples.length * 2));
          for (const [at, text] of [[0, "RIFF"], [8, "WAVEfmt "], [36, "data"]] as const) {
            [...text].forEach((char, index) => wav.setUint8(at + index, char.charCodeAt(0)));
          }
          wav.setUint32(4, 36 + samples.length * 2, true);
          wav.setUint32(16, 16, true); // the format's size, then: PCM, mono, 16 kHz, 16 bits
          wav.setUint16(20, 1, true);
          wav.setUint16(22, 1, true);
          wav.setUint32(24, 16_000, true);
          wav.setUint32(28, 32_000, true);
          wav.setUint16(32, 2, true);
          wav.setUint16(34, 16, true);
          wav.setUint32(40, samples.length * 2, true);
          samples.forEach((sample, index) => wav.setInt16(44 + index * 2, Math.max(-1, Math.min(1, sample)) * 0x7fff, true));
          audio = btoa(Array.from(new Uint8Array(wav.buffer), (byte) => String.fromCharCode(byte)).join(""));
        }
        let seconds = sound?.duration ?? 0;
        const frames: string[] = [];
        if (msg.data.video) {
          const video = document.createElement("video");
          video.muted = true;
          video.preload = "auto";
          await new Promise((resolve, reject) => {
            video.onloadeddata = resolve;
            video.onerror = () => reject(new Error(video.error?.message || "the browser can't play this video"));
            video.src = url;
          });
          if (Number.isFinite(video.duration)) seconds = video.duration;
          const scale = Math.min(1, 768 / Math.max(video.videoWidth, video.videoHeight));
          const canvas = document.createElement("canvas");
          canvas.width = Math.round(video.videoWidth * scale);
          canvas.height = Math.round(video.videoHeight * scale);
          const count = Math.max(1, Math.min(6, Math.ceil(seconds)));
          for (let index = 0; index < count; index++) {
            await new Promise((resolve) => {
              video.onseeked = resolve;
              video.currentTime = (seconds * (index + 0.5)) / count;
            });
            canvas.getContext("2d")!.drawImage(video, 0, 0, canvas.width, canvas.height);
            frames.push(canvas.toDataURL("image/jpeg", 0.8).split(",")[1]);
          }
        }
        app.ports.interopToElm.send({ tag: "MediaDecodeOk", key: msg.data.key, seconds, frames, audio });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "MediaDecodeErr", key: msg.data.key, error: String(error) });
      } finally {
        URL.revokeObjectURL(url);
      }
      break;
    }

    case "EncodeVoice": {
      try {
        const pcm = Uint8Array.from(atob(msg.data.pcm), (char) => char.charCodeAt(0));
        const samples = new Int16Array(pcm.buffer, 0, pcm.length >> 1);
        const packets: string[] = [];
        let failure: DOMException | null = null;
        const encoder = new AudioEncoder({
          output: (chunk) => {
            const packet = new Uint8Array(chunk.byteLength);
            chunk.copyTo(packet);
            packets.push(btoa(String.fromCharCode(...packet)));
          },
          error: (error) => (failure = error),
        });
        encoder.configure({ codec: "opus", sampleRate: 24_000, numberOfChannels: 1, bitrate: 24_000, opus: { frameDuration: 20_000 } });
        if (samples.length) {
          encoder.encode(
            new AudioData({ format: "s16", sampleRate: 24_000, numberOfChannels: 1, numberOfFrames: samples.length, timestamp: 0, data: samples }),
          );
        }
        await encoder.flush();
        encoder.close();
        if (failure) throw failure;
        const bars = Array.from({ length: 64 }, (_, bar) => {
          const part = samples.subarray((bar * samples.length) / 64, ((bar + 1) * samples.length) / 64);
          return part.reduce((sum, sample) => sum + Math.abs(sample), 0) / Math.max(1, part.length);
        });
        const loudest = Math.max(1, ...bars);
        const waveform = btoa(String.fromCharCode(...bars.map((bar) => Math.round((100 * bar) / loudest))));
        app.ports.interopToElm.send({ tag: "VoiceEncodeOk", id: msg.data.id, packets, waveform });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "VoiceEncodeErr", id: msg.data.id, error: String(error) });
      }
      break;
    }

    case "ReadLocalStorage": {
      try {
        const value = localStorage.getItem(msg.data.key);
        app.ports.interopToElm.send({ tag: "LocalStorageReadOk", key: msg.data.key, value });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "LocalStorageReadErr", key: msg.data.key, error: String(error) });
      }
      break;
    }

    case "WriteLocalStorage": {
      try {
        if (msg.data.value === null) localStorage.removeItem(msg.data.key);
        else localStorage.setItem(msg.data.key, msg.data.value);
        app.ports.interopToElm.send({ tag: "LocalStorageWriteOk", key: msg.data.key });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "LocalStorageWriteErr", key: msg.data.key, error: String(error) });
      }
      break;
    }

    case "OpenSocket": {
      try {
        const socket = new WebSocket(msg.data.url);
        socket.binaryType = "arraybuffer";
        // Elm keeps the instance as an opaque value and hands it back to send or close.
        socket.onopen = () =>
          app.ports.interopToElm.send({ tag: "SocketOpenOk", socket: socket as unknown as JsonValue });
        socket.onerror = () => {
          if (socket.readyState !== WebSocket.OPEN) {
            app.ports.interopToElm.send({ tag: "SocketOpenErr", error: `cannot connect to ${msg.data.url}` });
          }
        };
        socket.onmessage = (event) =>
          app.ports.interopToElm.send({
            tag: "SocketMessage",
            data: btoa(Array.from(new Uint8Array(event.data as ArrayBuffer), (byte) => String.fromCharCode(byte)).join("")),
          });
        socket.onclose = (event) =>
          app.ports.interopToElm.send({ tag: "SocketClosed", code: event.code, reason: event.reason });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "SocketOpenErr", error: String(error) });
      }
      break;
    }

    case "SendSocket": {
      try {
        if (!(msg.data.socket instanceof WebSocket)) throw new Error("not a WebSocket");
        // In order: each frame's encryption counter follows the previous one.
        for (const frame of msg.data.frames) msg.data.socket.send(Uint8Array.from(atob(frame), (char) => char.charCodeAt(0)));
        app.ports.interopToElm.send({ tag: "SocketSendOk" });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "SocketSendErr", error: String(error) });
      }
      break;
    }

    case "CloseSocket": {
      try {
        if (!(msg.data.socket instanceof WebSocket)) throw new Error("not a WebSocket");
        // Elm has moved on: no events from this socket after it asked to close it.
        msg.data.socket.onopen = msg.data.socket.onerror = msg.data.socket.onmessage = msg.data.socket.onclose = null;
        msg.data.socket.close();
        app.ports.interopToElm.send({ tag: "SocketCloseOk" });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "SocketCloseErr", error: String(error) });
      }
      break;
    }

    case "OpenDatabase": {
      try {
        const request = indexedDB.open(msg.data.name, 1);
        request.onupgradeneeded = () => request.result.createObjectStore("kv");
        // Like the socket, Elm keeps the database instance and hands it back.
        request.onsuccess = () =>
          app.ports.interopToElm.send({ tag: "DatabaseOpenOk", db: request.result as unknown as JsonValue });
        request.onerror = () =>
          app.ports.interopToElm.send({ tag: "DatabaseOpenErr", error: String(request.error) });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "DatabaseOpenErr", error: String(error) });
      }
      break;
    }

    case "ReadDatabase": {
      try {
        if (!(msg.data.db instanceof IDBDatabase)) throw new Error("not an IDBDatabase");
        const transaction = msg.data.db.transaction("kv", "readonly");
        const keys = transaction.objectStore("kv").getAllKeys();
        const values = transaction.objectStore("kv").getAll();
        transaction.oncomplete = () =>
          app.ports.interopToElm.send({
            tag: "DatabaseReadOk",
            entries: keys.result.map((key, index) => ({ key: String(key), value: String(values.result[index]) })),
          });
        transaction.onerror = () =>
          app.ports.interopToElm.send({ tag: "DatabaseReadErr", error: String(transaction.error) });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "DatabaseReadErr", error: String(error) });
      }
      break;
    }

    case "WriteDatabase": {
      try {
        if (!(msg.data.db instanceof IDBDatabase)) throw new Error("not an IDBDatabase");
        const transaction = msg.data.db.transaction("kv", "readwrite");
        for (const entry of msg.data.entries) {
          if (entry.value === null) transaction.objectStore("kv").delete(entry.key);
          else transaction.objectStore("kv").put(entry.value, entry.key);
        }
        transaction.oncomplete = () => app.ports.interopToElm.send({ tag: "DatabaseWriteOk" });
        transaction.onerror = () =>
          app.ports.interopToElm.send({ tag: "DatabaseWriteErr", error: String(transaction.error) });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "DatabaseWriteErr", error: String(error) });
      }
      break;
    }
  }
});
