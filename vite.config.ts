import tailwindcss from "@tailwindcss/vite";
import { defineConfig, type ProxyOptions } from "vite";
import elmPlugin from "vite-plugin-elm";

// The Ollama page calls Ollama on its own origin, so it also works through a tunnel. Ollama refuses
// hosts and origins that aren't local (a tunnel's included); behind the proxy the request is
// same-origin anyway, so send ones it allows.
const ollama: ProxyOptions = {
  target: "http://localhost:11434",
  changeOrigin: true,
  headers: { origin: "http://localhost" },
};

export default defineConfig({
  plugins: [elmPlugin(), tailwindcss()],
  server: {
    // Quick tunnels (`cloudflared tunnel --url http://localhost:5173`).
    allowedHosts: [".trycloudflare.com"],
    // Only what the page uses: a tunnel makes these public.
    proxy: { "/api/tags": ollama, "/api/chat": ollama, "/v1/systemone": ollama, "/v1/audio/transcriptions": ollama, "/v1/audio/speech": ollama },
  },
  preview: { proxy: { "/api/tags": ollama, "/api/chat": ollama, "/v1/systemone": ollama, "/v1/audio/transcriptions": ollama, "/v1/audio/speech": ollama } },
});
