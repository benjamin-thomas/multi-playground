// Usage: node tools/race.mjs <url> [trials=30] [cdpPort=9333]
// Types random bursts in the search field, waits for every answer, then checks
// that the list matches the field. Needs a Chrome started with
//   google-chrome --headless=new --remote-debugging-port=9333 --user-data-dir=/tmp/race-profile
// and the server in random mode, with the seed users (POST /_reset).
const [url, trials = "30", port = "9333"] = process.argv.slice(2)
const seed = ["ABC", "ABD", "Bob", "Jane", "John"]
const expected = (q) => seed.filter((n) => n.toLowerCase().includes(q.trim().toLowerCase())).sort((a, b) => a.localeCompare(b))
const sleep = (ms) => new Promise((r) => setTimeout(r, ms))

const target = await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: "PUT" })).json()
const ws = new WebSocket(target.webSocketDebuggerUrl)
await new Promise((r) => ws.addEventListener("open", r, { once: true }))
let id = 0
const pending = new Map()
ws.addEventListener("message", (e) => {
  const m = JSON.parse(e.data)
  if (m.id && pending.has(m.id)) { pending.get(m.id)(m); pending.delete(m.id) }
})
const send = (method, params = {}) => new Promise((r) => { const i = ++id; pending.set(i, r); ws.send(JSON.stringify({ id: i, method, params })) })
const evaluate = async (expr) => (await send("Runtime.evaluate", { expression: expr, returnByValue: true })).result.result.value

// Record every XHR as the page sees it: when it leaves, when it lands, and the list right after.
await send("Page.enable")
await send("Page.addScriptToEvaluateOnNewDocument", { source: `
  window.__log = []; window.__pending = 0
  const t0 = performance.now()
  const open = XMLHttpRequest.prototype.open, sendX = XMLHttpRequest.prototype.send
  XMLHttpRequest.prototype.open = function (m, u, ...rest) { this.__u = decodeURIComponent(String(u).replace(/.*search=/, "")); this.__m = m; return open.call(this, m, u, ...rest) }
  XMLHttpRequest.prototype.send = function (...a) {
    const u = this.__m === "GET" ? JSON.stringify(this.__u) : "POST"
    window.__log.push(Math.round(performance.now() - t0) + " → " + u)
    window.__pending++
    this.addEventListener("loadend", () => setTimeout(() => window.__pending-- && window.__log.push(Math.round(performance.now() - t0) + " ← " + u + "  status=" + this.status + "  list=" + [...document.querySelectorAll("ul.users li")].map(l => l.textContent.trim()).join(","))))
    return sendX.apply(this, a)
  }
  // React and Relay use fetch, not XHR.
  const fetchX = window.fetch
  window.fetch = function (input, init = {}) {
    const raw = String(input instanceof Request ? input.url : input)
    const method = init.method ?? (input instanceof Request ? input.method : "GET")
    const u = method === "GET" ? JSON.stringify(decodeURIComponent(raw.replace(/.*search=/, "").replace(/\\+/g, " "))) : "POST"
    window.__log.push(Math.round(performance.now() - t0) + " → " + u)
    window.__pending++
    const done = (status) => setTimeout(() => window.__pending-- && window.__log.push(Math.round(performance.now() - t0) + " ← " + u + "  status=" + status + "  list=" + [...document.querySelectorAll("ul.users li")].map(l => l.textContent.trim()).join(",")))
    return fetchX.call(this, input, init).then(
      (r) => r.clone().text().then(() => (done(r.status), r)),
      (e) => { done("error"); throw e })
  }
` })
await send("Page.navigate", { url })
await sleep(4000) // let elm-watch / the app boot
await evaluate(`document.querySelector('input[placeholder=Search]').focus()`)
const typeChar = (c) => send("Input.insertText", { text: c })
const key = async (commands) => {
  await send("Input.dispatchKeyEvent", { type: "rawKeyDown", key: "Backspace", code: "Backspace", windowsVirtualKeyCode: 8, commands })
  await send("Input.dispatchKeyEvent", { type: "keyUp", key: "Backspace", code: "Backspace", windowsVirtualKeyCode: 8 })
}
const backspace = () => key(["deleteBackward"])
const clear = () => key(["selectAll", "deleteBackward"])

let failures = 0
for (let t = 1; t <= Number(trials); t++) {
  // a burst from an empty field: typing towards "abc", with a few backspaces, 30 to 150 ms apart
  await clear()
  await sleep(3500)
  const keys = []
  let len = 0
  for (let n = 3 + Math.floor(Math.random() * 4); n > 0; n--) {
    if (len > 0 && Math.random() < 0.3) { keys.push("⌫"); len-- } else if (len < 3) { keys.push("abc"[len]); len++ } else { keys.push("⌫"); len-- }
  }
  for (const k of keys) { k === "⌫" ? await backspace() : await typeChar(k); await sleep(30 + Math.random() * 120) }
  // wait until every request of the burst has landed (the browser may queue some)
  await sleep(200)
  while ((await evaluate("window.__pending")) > 0) await sleep(100)
  await sleep(300)
  const field = await evaluate(`document.querySelector('input[placeholder=Search]').value`)
  const shown = await evaluate(`[...document.querySelectorAll('ul.users li')].map(li => li.textContent.trim())`)
  const ok = JSON.stringify(shown) === JSON.stringify(expected(field))
  const events = await evaluate(`window.__log.splice(0)`)
  if (!ok) failures++
  if (!ok) console.log(events.map((e) => "      " + e).join("\n"))
  console.log(`${String(t).padStart(2)} ${ok ? "ok  " : "BUG "} keys=${keys.join("")} field=${JSON.stringify(field)} shown=${JSON.stringify(shown)}${ok ? "" : " expected=" + JSON.stringify(expected(field))}`)
}
console.log(`\n${url}: ${failures} bug(s) / ${trials}`)
await fetch(`http://127.0.0.1:${port}/json/close/${target.id}`)
process.exit(0)
