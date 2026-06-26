// Static server for the built app in public/, using Bun's built-in HTTP server.
const root = new URL("../public/", import.meta.url).pathname
const wanted = Number(Bun.env.PORT ?? 5050)

const handler = {
  async fetch(req: Request) {
    const path = decodeURIComponent(new URL(req.url).pathname)
    const rel = (path === "/" ? "/index.html" : path).replace(/^\/+/, "")
    if (!(root + rel).startsWith(root)) return new Response("Forbidden", {status: 403})
    const file = Bun.file(root + rel)
    // No caching — always serve the freshly built bundle (avoids a stale app.js after rebuild).
    const headers = {"Cache-Control": "no-store, must-revalidate"}
    return (await file.exists())
      ? new Response(file, {headers})
      : new Response("Not found", {status: 404})
  },
}

// If the preferred port is taken (e.g. the preview panel is already serving), step to the
// next free one instead of crashing.
let server
for (let port = wanted; port < wanted + 20; port++) {
  try {
    server = Bun.serve({port, ...handler})
    break
  } catch (e: any) {
    if (e?.code !== "EADDRINUSE") throw e
  }
}

if (!server) {
  console.error(`No free port in ${wanted}–${wanted + 19}.`)
  process.exit(1)
}
if (server.port !== wanted) {
  console.log(`Port ${wanted} was busy — using ${server.port} instead.`)
}
console.log(`Aquarium Solver running at http://localhost:${server.port}`)
