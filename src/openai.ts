import type { JsonValue } from "./Main.elm";

// The TS half of `OpenAI.Stream`: streams a response (server-sent events) back to Elm line by line,
// since elm/http only hands Elm a whole body. Wire it to any pair of ports:
//   app.ports.openaiOut.subscribe((msg) => openai(msg, app.ports.openaiIn.send));
//
// Each `Start` gets `Started` (with its `AbortController`, which Elm keeps as an opaque value),
// then a `Line` per non-empty line, then exactly one of `Ended`, `Aborted` or `Failed`.
// `Failed` has the HTTP status and body text for an error response, or `status: null` when the
// connection failed (before or during the response).
// `Abort` stops a stream: its reply is that stream's `Aborted`, and no `Line` follows the abort.
// Aborting a stream that already ended does nothing. An `Abort` whose `controller` is not an
// `AbortController` stops nothing and gets `Failed` (`status: null`) for its `id`.

export type OpenAIIn =
  | { tag: "Start"; id: string; url: string; headers: Record<string, string>; body: JsonValue }
  | { tag: "Abort"; id: string; controller: JsonValue };

export type OpenAIOut =
  | { tag: "Started"; id: string; controller: JsonValue }
  | { tag: "Line"; id: string; line: string }
  | { tag: "Ended"; id: string }
  | { tag: "Aborted"; id: string }
  | { tag: "Failed"; id: string; status: number | null; error: string };

export async function openai(msg: OpenAIIn, send: (msg: OpenAIOut) => void): Promise<void> {
  switch (msg.tag) {
    case "Start": {
      const controller = new AbortController();
      // Before the request, so Elm can abort while waiting for the response headers.
      send({ tag: "Started", id: msg.id, controller: controller as unknown as JsonValue });
      try {
        const response = await fetch(msg.url, {
          method: "POST",
          headers: { "Content-Type": "application/json", ...msg.headers },
          body: JSON.stringify(msg.body),
          signal: controller.signal,
        });
        if (!response.ok) {
          send({ tag: "Failed", id: msg.id, status: response.status, error: await response.text() });
          break;
        }
        if (response.body) {
          const reader = response.body.getReader();
          const decoder = new TextDecoder();
          let rest = "";
          for (;;) {
            const chunk = await reader.read();
            // A line can span chunks (and a character, bytes): keep the unterminated tail for the next
            // chunk, and flush it when the body ends.
            const lines = (rest + decoder.decode(chunk.value, { stream: !chunk.done })).split("\n");
            rest = chunk.done ? "" : lines.pop()!;
            for (const raw of lines) {
              // Elm may abort while handling a line: nothing more after that.
              controller.signal.throwIfAborted();
              const line = raw.replace(/\r$/, "");
              if (line !== "") send({ tag: "Line", id: msg.id, line });
            }
            if (chunk.done) break;
          }
        }
        send({ tag: "Ended", id: msg.id });
      } catch (error) {
        send(
          controller.signal.aborted
            ? { tag: "Aborted", id: msg.id }
            : { tag: "Failed", id: msg.id, status: null, error: String(error) },
        );
      }
      break;
    }

    case "Abort": {
      if (msg.controller instanceof AbortController) msg.controller.abort();
      else send({ tag: "Failed", id: msg.id, status: null, error: "not an AbortController" });
      break;
    }
  }
}
