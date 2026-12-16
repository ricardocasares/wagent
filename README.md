# wagent

A WhatsApp Web client written in Elm, with an assistant that runs on the model built into Chrome.

**[Open the app](https://ricardocasares.github.io/wagent/)**

- **No server.** The browser talks to WhatsApp directly. The protocol and its encryption are written in Elm (`src/WhatsApp/`), and TypeScript only passes messages to the WebSocket, IndexedDB and other browser APIs. Keys and messages are stored in the browser.
- **A private assistant.** It can list chats, read messages, open files, and prepare messages, polls and groups. The model runs on your computer, so what it reads isn't sent to an AI service.
- **You approve what goes out.** Messages, polls and groups the assistant prepares wait for your confirmation.

This is an unofficial client, not affiliated with WhatsApp.

## Using it

Open the app and link it to your account from your phone, like WhatsApp Web.

The assistant needs Chrome 148 or later on a computer, with `chrome://flags/#prompt-api-tool-use` set to Enabled. Chrome downloads the model the first time.

## Development

You need [Bun](https://bun.sh).

```sh
bun install
bun run dev    # development server
bun run test   # Elm tests
bun run build  # type check and build into dist/
```

Every push to `main` is tested, built and deployed to GitHub Pages (`.github/workflows/ci.yml`); pull requests are tested and built. The build uses relative paths, so any static host works.

[AGENTS.md](AGENTS.md) describes the architecture and conventions.
