import { defineConfig } from "vite";
import preact from "@preact/preset-vite";

// In development the API runs separately: `lake exe polity serve` on :8070.
export default defineConfig({
  plugins: [preact()],
  server: {
    port: 5180,
    proxy: { "/api": "http://127.0.0.1:8070" },
  },
});
