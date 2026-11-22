import { useEffect, useState } from "react"

// Naive: every answer is applied as it lands, whatever its age. Kept as the
// reference: it shows both bugs.

const api = "http://127.0.0.1:4400"

type User = { id: string; name: string }

async function fetchUsers(search: string): Promise<User[]> {
  const response = await fetch(`${api}/api/users?${new URLSearchParams({ search })}`)
  return (await response.json()).users
}

export function App() {
  const [search, setSearch] = useState("")
  const [users, setUsers] = useState<User[]>([])
  const [dialogOpen, setDialogOpen] = useState(false)

  useEffect(() => {
    fetchUsers(search).then(setUsers)
  }, [search])

  const onCreated = (users: User[]) => {
    setUsers(users)
    setDialogOpen(false)
  }

  return (
    <div>
      <h1>Users (React)</h1>
      <header>
        <input placeholder="Search" value={search} onChange={(e) => setSearch(e.target.value)} autoFocus />
        <button onClick={() => setDialogOpen(true)}>New user</button>
      </header>
      {users.length === 0 ? (
        <p className="empty">No users</p>
      ) : (
        <ul className="users">
          {users.map((user) => (
            <li key={user.id}>{user.name}</li>
          ))}
        </ul>
      )}
      {dialogOpen && <NewUserDialog search={search} onCreated={onCreated} onClose={() => setDialogOpen(false)} />}
    </div>
  )
}

function NewUserDialog({
  search,
  onCreated,
  onClose,
}: {
  search: string
  onCreated: (users: User[]) => void
  onClose: () => void
}) {
  const [name, setName] = useState("")
  const [saving, setSaving] = useState(false)

  const save = async () => {
    setSaving(true)
    try {
      const response = await fetch(`${api}/api/users`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ name, search }),
      })
      if (!response.ok) throw new Error(response.statusText)
      onCreated((await response.json()).users)
    } catch {
      setSaving(false)
    }
  }

  return (
    <div className="backdrop">
      <form
        className="dialog"
        onSubmit={(e) => {
          e.preventDefault()
          save()
        }}
      >
        <h2>New user</h2>
        <input placeholder="Name" value={name} onChange={(e) => setName(e.target.value)} autoFocus />
        <div className="actions">
          <button type="button" onClick={onClose} disabled={saving}>
            Cancel
          </button>
          <button type="submit" disabled={saving || name === ""}>
            {saving ? "Saving…" : "Save"}
          </button>
        </div>
      </form>
    </div>
  )
}
