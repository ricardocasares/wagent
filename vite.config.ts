import elm from "vite-plugin-elm";
import css from "@tailwindcss/vite";
import { defineConfig, type ProxyOptions } from "vite";

// The OpenAI-compatible server. vercel.json does the same in production.
const openai: ProxyOptions = { target: "https://cliproxy-40700f.fly.dev", changeOrigin: true };
const proxy = { "/v1": openai };

export default defineConfig({
  server: { proxy },
  preview: { proxy },
  plugins: [elm(), css()],
});
