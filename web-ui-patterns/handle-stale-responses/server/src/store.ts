export type User = { id: string; name: string; createdAt: string }

const seed = ["ABC", "ABD", "John", "Jane", "Bob"]

const day = 86_400_000
let users: User[] = []
let nextId = 1

// Back to the seed, as after a restart.
export function resetUsers() {
  users = seed.map((name, i) => ({
    id: String(i + 1),
    name,
    createdAt: new Date(Date.now() - (seed.length - i) * day).toISOString(),
  }))
  nextId = users.length + 1
}
resetUsers()

// Alphabetical, case-insensitive substring: the same rule for REST and GraphQL.
export function searchUsers(search: string | null | undefined): User[] {
  const needle = (search ?? "").trim().toLowerCase()
  return users
    .filter((u) => u.name.toLowerCase().includes(needle))
    .toSorted((a, b) => a.name.localeCompare(b.name))
}

export function createUser(name: string): User {
  const user = { id: String(nextId++), name, createdAt: new Date().toISOString() }
  users.push(user)
  return user
}
