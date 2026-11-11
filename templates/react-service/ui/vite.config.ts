import { defineConfig } from "vite";
import react from "@vitejs/plugin-react";

// https://vite.dev/config/
export default defineConfig({
  plugins: [react()],
  server: {
    port: {{web_port}},
    // the Rust service ("api" in Emacs's Run panel) answers /api and /health
    proxy: {
      "/api": "http://127.0.0.1:{{port}}",
      "/health": "http://127.0.0.1:{{port}}",
    },
  },
});
