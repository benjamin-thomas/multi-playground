import { useEffect, useState } from "react";

// Tagged sequence: each request stays where it is used (the search in App, the
// creation in the dialog), but goes through a shared fetchLatest(tag, ...).
// Requests that compete for the same state share a tag: here, "users", for
// both the search and the creation.

const api = "http://127.0.0.1:4400";

type User = { id: string; name: string; };

// As in Elm: a number per tag, taken at departure, compared at arrival.
// Every request runs to its end; a stale answer is simply never delivered.
const versions: Map<string, number> = new Map();

const fetchLatest = (tag: string, input: RequestInfo | URL, init?: RequestInit): Promise<Response> => {
  // Tagged at departure
  const curr = (versions.get(tag) || 0) + 1;
  versions.set(tag, curr);

  return new Promise((resolve, reject) => {
    fetch(input, init).then(data => {
      // Checked at arrival
      if (curr === versions.get(tag)) resolve(data);
    }).catch(err => {
      if (curr === versions.get(tag)) reject(err);
    });
  });
};

async function fetchUsers(search: string): Promise<User[]> {
  const response = await fetchLatest('users', `${api}/api/users?${new URLSearchParams({ search })}`);
  return (await response.json()).users;
}

export function App() {
  const [search, setSearch] = useState("");
  const [users, setUsers] = useState<User[]>([]);
  const [dialogOpen, setDialogOpen] = useState(false);

  useEffect(() => {
    fetchUsers(search).then(setUsers);
  }, [search]);

  const onCreated = (users: User[]) => {
    setUsers(users);
    setDialogOpen(false);
  };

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
  );
}

function NewUserDialog({
  search,
  onCreated,
  onClose,
}: {
  search: string;
  onCreated: (users: User[]) => void;
  onClose: () => void;
}) {
  const [name, setName] = useState("");
  const [saving, setSaving] = useState(false);

  const save = async () => {
    setSaving(true);
    try {
      const response = await fetchLatest('users', `${api}/api/users`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ name, search }),
      });
      if (!response.ok) throw new Error(response.statusText);
      onCreated((await response.json()).users);
    } catch {
      setSaving(false);
    }
  };

  return (
    <div className="backdrop">
      <form
        className="dialog"
        onSubmit={(e) => {
          e.preventDefault();
          save();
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
  );
}
