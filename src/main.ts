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

// What Chrome's model is asked to take in and give back, the same each time. The languages are all it knows.
const languages = ["en", "es", "de", "fr", "ja"];
const modelOptions: LanguageModelCreateCoreOptions = {
  expectedInputs: [{ type: "text", languages }, { type: "image" }, { type: "audio" }, { type: "tool-call" }, { type: "tool-response" }],
  expectedOutputs: [{ type: "text", languages }, { type: "tool-call" }],
};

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
    case "CheckModel": {
      try {
        if (!("LanguageModel" in window)) {
          app.ports.interopToElm.send({ tag: "ModelCheckOk", availability: "Unsupported" });
        } else if (!("LanguageModelToolCall" in window)) {
          app.ports.interopToElm.send({ tag: "ModelCheckOk", availability: "Toolless" });
        } else {
          // Downloading, for another page or an earlier visit: asking for it too joins that download.
          const availability = (
            { unavailable: "Unavailable", downloadable: "Downloadable", downloading: "Downloadable", available: "Available" } as const
          )[await LanguageModel.availability(modelOptions)];
          app.ports.interopToElm.send({ tag: "ModelCheckOk", availability });
        }
      } catch (error) {
        app.ports.interopToElm.send({ tag: "ModelCheckErr", error: String(error) });
      }
      break;
    }

    case "DownloadModel": {
      try {
        const session = await LanguageModel.create({
          ...modelOptions,
          monitor: (monitor) =>
            monitor.addEventListener("downloadprogress", (event) =>
              app.ports.interopToElm.send({ tag: "ModelDownloadProgress", loaded: (event as ProgressEvent).loaded }),
            ),
        });
        session.destroy();
        app.ports.interopToElm.send({ tag: "ModelDownloadOk" });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "ModelDownloadErr", error: String(error) });
      }
      break;
    }

    case "Prompt": {
      const { id, system, tools, messages } = msg.data;
      const controller = new AbortController();
      const { signal } = controller;
      // Before the session, so Elm can abort while the model loads and reads.
      app.ports.interopToElm.send({ tag: "PromptStarted", id, controller: controller as unknown as JsonValue });
      let session: LanguageModel | null = null;
      try {
        const turns = messages.map(
          ({ role, content }): LanguageModelMessage => ({
            role: role === "User" ? "user" : "assistant",
            content: content.map((part): LanguageModelMessageContent => {
              switch (part.tag) {
                case "Text":
                  return { type: "text", value: part.data };
                case "Image":
                  return { type: "image", value: Uint8Array.from(atob(part.data), (char) => char.charCodeAt(0)) };
                case "Audio":
                  return { type: "audio", value: Uint8Array.from(atob(part.data), (char) => char.charCodeAt(0)) };
                case "ToolCall": {
                  const { id: callId, name, arguments: args } = part.data;
                  return { type: "tool-call", value: new LanguageModelToolCall({ callId, name, arguments: args as object }) };
                }
                case "ToolResponse": {
                  const { id: callId, name, content: value } = part.data;
                  return { type: "tool-response", value: new LanguageModelToolSuccess({ callId, name, result: [{ type: "text", value }] }) };
                }
              }
            }),
          }),
        );
        session = await LanguageModel.create({
          ...modelOptions,
          tools: tools.map(({ name, description, parameters }) => ({ name, description, inputSchema: parameters as object })),
          initialPrompts: [{ role: "system", content: system }],
          signal,
        });
        // One by one, and not as initial prompts: what doesn't fit pushes the oldest out instead of failing.
        for (const turn of turns.slice(0, -1)) await session.append([turn], { signal });
        const reader = session.promptStreaming(turns.slice(-1), { signal }).getReader();
        for (let chunk = await reader.read(); !chunk.done; chunk = await reader.read()) {
          if (typeof chunk.value === "string") {
            app.ports.interopToElm.send({ tag: "PromptText", id, text: chunk.value });
          } else if (chunk.value.type === "tool-call") {
            const { callId, name, arguments: args } = chunk.value.value;
            app.ports.interopToElm.send({ tag: "PromptCall", id, call: { id: callId, name, arguments: (args ?? {}) as JsonValue } });
          } else {
            throw new Error(`the model answered with ${chunk.value.type}`);
          }
        }
        app.ports.interopToElm.send({ tag: "PromptOk", id });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "PromptErr", id, error: String(error) });
      } finally {
        session?.destroy();
      }
      break;
    }

    case "AbortPrompt": {
      try {
        if (!(msg.data.controller instanceof AbortController)) throw new Error("not an AbortController");
        msg.data.controller.abort();
        app.ports.interopToElm.send({ tag: "PromptAbortOk" });
      } catch (error) {
        app.ports.interopToElm.send({ tag: "PromptAbortErr", error: String(error) });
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
