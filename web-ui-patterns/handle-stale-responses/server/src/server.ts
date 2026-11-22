import { readFileSync } from "node:fs"
import { createServer, type IncomingMessage, type ServerResponse } from "node:http"
import { runGraphQL } from "./graphql.ts"
import { getLatency, legDelay, setLatency, sleep, type Kind } from "./latency.ts"
import { createUser, resetUsers, searchUsers } from "./store.ts"

// Fixed, not read from PORT: foreman sets PORT for every process it starts,
// and the front ends expect the API on 4400.
const host = "127.0.0.1"
const port = 4400

const landingPage = new URL("../index.html", import.meta.url)

let requestCount = 0

const clock = () => new Date().toISOString().slice(11, 23)
const log = (id: number, message: string) => console.log(`${clock()}  #${String(id).padEnd(3)} ${message}`)

async function readJson(req: IncomingMessage): Promise<any> {
  let raw = ""
  for await (const chunk of req) raw += chunk
  return raw ? JSON.parse(raw) : {}
}

function send(res: ServerResponse, status: number, body: unknown) {
  res.writeHead(status, { "content-type": "application/json" })
  res.end(JSON.stringify(body))
}

// The user names an answer carries, for the log: the REST `users`, or the
// first list of users found in a GraphQL answer.
function names(body: unknown): string | null {
  if (Array.isArray(body)) {
    if (body.every((u) => typeof u?.name === "string")) return `[${body.map((u) => u.name).join(", ")}]`
    return null
  }
  if (body && typeof body === "object") {
    for (const value of Object.values(body)) {
      const found = names(value)
      if (found) return found
    }
  }
  return null
}

// What the request asks for, and the work it does once it reaches the store.
type Route = { kind: Kind; label: string; search?: string; handle: () => unknown | Promise<unknown> }

async function route(req: IncomingMessage, url: URL): Promise<Route | null> {
  if (req.method === "GET" && url.pathname === "/api/users") {
    const search = url.searchParams.get("search") ?? ""
    return {
      kind: "read",
      search,
      label: `GET  /api/users search=${JSON.stringify(search)}`,
      handle: () => ({ users: searchUsers(search) }),
    }
  }
  if (req.method === "POST" && url.pathname === "/api/users") {
    // The answer re-reads the list under the page's search, since only the
    // server knows what the filtered list now holds.
    const { name, search = "" } = await readJson(req)
    return {
      kind: "write",
      label: `POST /api/users name=${JSON.stringify(name)} search=${JSON.stringify(search)}`,
      handle: () => {
        createUser(String(name))
        return { users: searchUsers(String(search)) }
      },
    }
  }
  if (req.method === "POST" && url.pathname === "/graphql") {
    const body = await readJson(req)
    return {
      kind: /^\s*mutation\b/.test(body.query ?? "") ? "write" : "read",
      search: body.variables?.search,
      label: `POST /graphql ${body.operationName ?? "(anonymous)"} ${JSON.stringify(body.variables ?? {})}`,
      handle: () => runGraphQL(body),
    }
  }
  return null
}

const server = createServer(async (req, res) => {
  res.setHeader("access-control-allow-origin", "*")
  res.setHeader("access-control-allow-headers", "content-type")
  res.setHeader("access-control-allow-methods", "GET, POST, OPTIONS")
  if (req.method === "OPTIONS") return res.writeHead(204).end()

  const url = new URL(req.url ?? "/", `http://${req.headers.host}`)

  // Out of band: no latency, no request number.
  if (url.pathname === "/" && req.method === "GET") {
    res.writeHead(200, { "content-type": "text/html; charset=utf-8" })
    return res.end(readFileSync(landingPage))
  }
  if (url.pathname === "/_reset" && req.method === "POST") {
    resetUsers()
    console.log(`${clock()}  ↺ users reset to the seed`)
    return send(res, 200, { users: searchUsers("") })
  }
  if (url.pathname === "/_latency") {
    if (req.method === "POST") setLatency(await readJson(req))
    return send(res, 200, getLatency())
  }

  const id = ++requestCount
  try {
    const r = await route(req, url)
    if (!r) return send(res, 404, { error: "not found" })

    const inbound = legDelay(r.kind, "inbound", r.search)
    const outbound = legDelay(r.kind, "outbound", r.search)
    log(id, `→ ${r.label}  (reaches the store in ${inbound}ms)`)
    await sleep(inbound)
    const body = await r.handle()
    log(id, `  handled          (answer lands in ${outbound}ms)`)
    await sleep(outbound)
    if (res.destroyed || req.socket.destroyed) {
      log(id, `✗ cancelled by the client before its answer ${names(body) ?? ""}`)
      return
    }
    send(res, 200, body)
    log(id, `← answered ${names(body) ?? ""}`)
  } catch (error) {
    log(id, `✗ ${error}`)
    send(res, 500, { error: String(error) })
  }
})

server.listen(port, host, () => {
  console.log(`http://${host}:${port}  latency (each way): ${JSON.stringify(getLatency())}`)
  console.log(`pages: /   REST: /api/users   GraphQL: /graphql   latency: GET|POST /_latency   reset: POST /_reset`)
})
