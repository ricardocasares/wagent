# wagent

A WhatsApp Web client written in Elm, with an assistant that runs on Codex, with your ChatGPT account.

**[Open the app](https://ricardocasares.github.io/wagent/)**

- **No server.** The browser talks to WhatsApp directly. The protocol and its encryption are written in Elm (`src/WhatsApp/`), and TypeScript only passes messages to the WebSocket, IndexedDB and other browser APIs. Keys and messages are stored in the browser.
- **An assistant.** It can list chats, read messages, open files, and prepare messages, polls and groups. It runs on Codex, so what it reads and what you attach go to OpenAI.
- **You approve what goes out.** Messages, polls and groups the assistant prepares wait for your confirmation.

This is an unofficial client, not affiliated with WhatsApp.

## Using it

Open the app and link it to your account from your phone, like WhatsApp Web.

The assistant signs in with your ChatGPT account, the way the Codex CLI does: it shows a code to enter at OpenAI. chatgpt.com doesn't accept calls from other sites, so they go through a relay: the development server's (`bun run dev`, `vite.config.ts`) or Vercel's (`vercel.json`). The assistant works there, not on GitHub Pages.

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
