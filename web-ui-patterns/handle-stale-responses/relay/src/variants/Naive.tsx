import { Suspense, useDeferredValue, useState } from "react";
import { graphql, useFragment, useLazyLoadQuery, useMutation } from "react-relay";
import { Environment, Network, RecordSource, Store, type FetchFunction } from "relay-runtime";
import type { NaiveUsersQuery } from "./__generated__/NaiveUsersQuery.graphql.ts";
import type { NaiveUserList_query$key } from "./__generated__/NaiveUserList_query.graphql.ts";
import type { NaiveCreateUserMutation } from "./__generated__/NaiveCreateUserMutation.graphql.ts";

// Naive: Relay writes every answer into its store as it lands. Kept as the
// reference.
//
// The store keeps one entry per field and arguments: users(search:"ab") and
// users(search:"abc") are two entries, and the screen reads the one of the
// current search. A late answer for "ab" lands in its own entry, not in the
// one on screen: scenario 1 is settled by the store, for free.
//
// Scenario 2 is not. The mutation stores its list under its own payload
// (createUser(...).query), not under the root that the screen reads: the new
// user never shows up.

const fetchGraphQL: FetchFunction = async (operation, variables) => {
  const response = await fetch("http://127.0.0.1:4400/graphql", {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify({ query: operation.text, variables, operationName: operation.name }),
  });
  return response.json();
};

export const environment = new Environment({
  network: Network.create(fetchGraphQL),
  store: new Store(new RecordSource()),
});

export function App() {
  const [search, setSearch] = useState("");
  const [dialogOpen, setDialogOpen] = useState(false);
  const deferredSearch = useDeferredValue(search);

  return (
    <div>
      <h1>Users (Relay)</h1>
      <header>
        <input placeholder="Search" value={search} onChange={(e) => setSearch(e.target.value)} autoFocus />
        <button onClick={() => setDialogOpen(true)}>New user</button>
      </header>
      <Suspense fallback={<p className="empty">Loading…</p>}>
        <Users search={deferredSearch} />
      </Suspense>
      {dialogOpen && <NewUserDialog search={search} onClose={() => setDialogOpen(false)} />}
    </div>
  );
}

function Users({ search }: { search: string; }) {
  const data = useLazyLoadQuery<NaiveUsersQuery>(
    graphql`
      query NaiveUsersQuery($search: String!) {
        ...NaiveUserList_query @arguments(search: $search)
      }
    `,
    { search },
  );
  return <UserList query={data} />;
}

function UserList({ query }: { query: NaiveUserList_query$key; }) {
  const { users } = useFragment(
    graphql`
      fragment NaiveUserList_query on Query @argumentDefinitions(search: { type: "String!" }) {
        users(search: $search) {
          id
          name
        }
      }
    `,
    query,
  );

  if (users.length === 0) return <p className="empty">No users</p>;
  return (
    <ul className="users">
      {users.map((user) => (
        <li key={user.id}>{user.name}</li>
      ))}
    </ul>
  );
}

function NewUserDialog({ search, onClose }: { search: string; onClose: () => void; }) {
  const [name, setName] = useState("");
  // The answer re-reads the list under the current search, so only the
  // server decides whether the new user belongs to it.
  const [commit, saving] = useMutation<NaiveCreateUserMutation>(graphql`
    mutation NaiveCreateUserMutation($name: String!, $search: String!) {
      createUser(name: $name) {
        query {
          ...NaiveUserList_query @arguments(search: $search)
        }
      }
    }
  `);

  const save = () => commit({ variables: { name, search }, onCompleted: onClose });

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
