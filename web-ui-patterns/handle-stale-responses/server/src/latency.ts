// A request crosses the network twice: on its way in, then on its way back.
// The store is read or written between the two legs, so a request sent first
// can reach the store last, and answer first or last: every order happens.

// "two-chars": no latency, except a read searching exactly 2 characters,
// slowed by slowMs on one leg (slowLeg). The same bug, every time.
// "fixed": every request, read or write, answers fixedMs after it reached the
// store, which it reaches at once: a slow but steady back end.
export type Mode = "random" | "none" | "two-chars" | "fixed"
export type Kind = "read" | "write"
export type Leg = "inbound" | "outbound"

type Settings = { mode: Mode; readMaxMs: number; writeMaxMs: number; slowMs: number; slowLeg: Leg; fixedMs: number }

const fromEnv = (name: string, fallback: number) => Number(process.env[name] ?? fallback)

const settings: Settings = {
  mode: process.env.LATENCY === "none" ? "none" : "random",
  readMaxMs: fromEnv("READ_MAX_MS", 1500),
  writeMaxMs: fromEnv("WRITE_MAX_MS", 1500),
  slowMs: 1000,
  slowLeg: "outbound",
  fixedMs: 400,
}

export const getLatency = (): Settings => ({ ...settings })

export function setLatency(next: Partial<Settings>) {
  if (next.mode === "random" || next.mode === "none" || next.mode === "two-chars" || next.mode === "fixed")
    settings.mode = next.mode
  if (typeof next.readMaxMs === "number" && next.readMaxMs >= 0) settings.readMaxMs = next.readMaxMs
  if (typeof next.writeMaxMs === "number" && next.writeMaxMs >= 0) settings.writeMaxMs = next.writeMaxMs
  if (typeof next.slowMs === "number" && next.slowMs >= 0) settings.slowMs = next.slowMs
  if (next.slowLeg === "inbound" || next.slowLeg === "outbound") settings.slowLeg = next.slowLeg
  if (typeof next.fixedMs === "number" && next.fixedMs >= 0) settings.fixedMs = next.fixedMs
}

// One leg of the trip, drawn afresh for each leg.
export function legDelay(kind: Kind, leg: Leg, search?: string): number {
  if (settings.mode === "none") return 0
  if (settings.mode === "fixed") return leg === "outbound" ? settings.fixedMs : 0
  if (settings.mode === "two-chars")
    return kind === "read" && search?.length === 2 && leg === settings.slowLeg ? settings.slowMs : 0
  const max = kind === "read" ? settings.readMaxMs : settings.writeMaxMs
  return Math.round(Math.random() * max)
}

export const sleep = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms))
