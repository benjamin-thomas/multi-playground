import { useEffect, useState } from "react";

// Cleanup: the controller is local to the effect, and the effect's cleanup
// aborts it (`return () => ctrl.abort()`). That settles the search. For the
// creation, a `counter` dependency, bumped when saving starts, re-runs the
// effect so that its cleanup aborts the search in flight.
//
// Known flaw: re-running the effect also sends the search again. That extra
// search is useless, and it can read the store before the creation writes:
// its late answer would then hide the new user.

const api = "http://127.0.0.1:4400";

type User = { id: string; name: string; };

async function fetchUsers(ctrl: AbortController, search: string): Promise<User[]> {
  const response = await fetch(`${api}/api/users?${new URLSearchParams({ search })}`, { signal: ctrl.signal });
  return (await response.json()).users;
}

export function App() {
  const [counter, setCounter] = useState(0);
  const [search, setSearch] = useState("");
  const [users, setUsers] = useState<User[]>([]);
  const [dialogOpen, setDialogOpen] = useState(false);

  useEffect(() => {
    const ctrl = new AbortController();
    fetchUsers(ctrl, search)
      .then(setUsers)
      .catch(err => { if (!ctrl.signal.aborted) throw err; });

    return () => ctrl.abort();
  }, [search, counter]);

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
      {dialogOpen && <NewUserDialog onSaveStart={() => setCounter(n => n + 1)} search={search} onCreated={onCreated} onClose={() => setDialogOpen(false)} />}
    </div>
  );
}

function NewUserDialog({
  search,
  onSaveStart,
  onCreated,
  onClose,
}: {
  search: string;
  onSaveStart: () => void;
  onCreated: (users: User[]) => void;
  onClose: () => void;
}) {
  const [name, setName] = useState("");
  const [saving, setSaving] = useState(false);

  const save = async () => {
    setSaving(true);

    onSaveStart();
    const ctrl = new AbortController();
    fetch(`${api}/api/users`, {
      signal: ctrl.signal,
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ name, search }),
    }).then(response => {
      if (!response.ok) throw new Error(response.statusText);
      response.json().then(({ users }) => onCreated(users));
    }).catch(err => {
      if (!ctrl.signal.aborted) throw err;
      setSaving(false);
    });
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
