import { useEffect, useRef, useState } from "react";

// Sequence: a number in a useRef, taken at departure, compared at arrival.

const api = "http://127.0.0.1:4400";

type User = { id: string; name: string; };

async function fetchUsers(search: string): Promise<User[]> {
  const response = await fetch(`${api}/api/users?${new URLSearchParams({ search })}`);
  return (await response.json()).users;
}

export function App() {
  const latest = useRef(0);
  const [search, setSearch] = useState("");
  const [users, setUsers] = useState<User[]>([]);
  const [dialogOpen, setDialogOpen] = useState(false);


  useEffect(() => {
    latest.current = latest.current + 1;

    const curr = latest.current;
    fetchUsers(search).then((users) => {
      if (curr === latest.current) setUsers(users);
    });
  }, [search]);

  return (
    <div>
      <h1>Users (React)</h1>
      <header>
        <input placeholder="Search" value={search} onChange={(e) => {
          setSearch(e.target.value);
        }} autoFocus />
        <button onClick={() => setDialogOpen(true)}>New user</button>
      </header>
      {users.length === 0 ? (
        <p className="empty">No users</p>
      ) : (
        <ul className="users">
          {
            users.map((user) =>
              <li key={user.id}>{user.name}</li>
            )
          }
        </ul>
      )}
      {
        dialogOpen && <NewUserDialog
          onSave={async ({ name }) => {
            latest.current = latest.current + 1;
            const curr = latest.current;
            try {
              const response = await fetch(`${api}/api/users`, {
                method: "POST",
                headers: { "content-type": "application/json" },
                body: JSON.stringify({ name, search }),
              });
              if (!response.ok) throw new Error(response.statusText);
              const users = (await response.json()).users;
              if (curr === latest.current) setUsers(users);
            } catch {
              // TODO: improve error handler from the user's perspective
              console.error("Creating user failed...");
            } finally {
              setDialogOpen(false);
            }
          }}
          onClose={() => setDialogOpen(false)} />
      }
    </div>
  );
}

function NewUserDialog({
  onSave,
  onClose,
}: {
  onSave: ({ name }: { name: string; }) => Promise<void>;
  onClose: () => void;
}) {
  const [name, setName] = useState("");
  const [saving, setSaving] = useState(false);

  const save = async () => {
    setSaving(true);
    await onSave({ name });
    setSaving(false);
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
        <input placeholder="Name" value={name} onChange={(e) => {
          setName(e.target.value);
        }} autoFocus />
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
