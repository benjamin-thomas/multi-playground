import { defineConfig } from "vite"
import react from "@vitejs/plugin-react"
import relay from "vite-plugin-relay"

export default defineConfig({
  plugins: [react(), relay],
  server: { host: "127.0.0.1", port: 4404, strictPort: true },
})
