import { Elm } from "./Main.elm";
import type { JsonValue } from "./Main.elm";
import "./style.css";
import { ollama, type OllamaIn } from "./ollama.ts";

const darkQuery = window.matchMedia("(prefers-color-scheme: dark)");
const colorScheme = (prefersDark: boolean) => (prefersDark ? "Dark" : "Light");

const app = Elm.Main.init({
  flags: {
    scheme: colorScheme(darkQuery.matches),
    seed: btoa(String.fromCharCode(...crypto.getRandomValues(new Uint8Array(64)))),
  },
});

darkQuery.addEventListener("change", (event) => {
  app.ports.interopToElm.send({
    tag: "SystemColorSchemeChanged",
    scheme: colorScheme(event.matches),
  });
});

app.ports.interopFromElm.subscribe((msg) => {
  switch (msg.tag) {
    case "StreamOllama": {
      // Built by `Ollama.Stream`, whose shape `OllamaIn` mirrors.
      void ollama(msg.data.message as OllamaIn, (event) => app.ports.interopToElm.send({ tag: "OllamaEvent", event }));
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
        localStorage.setItem(msg.data.key, msg.data.value);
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
