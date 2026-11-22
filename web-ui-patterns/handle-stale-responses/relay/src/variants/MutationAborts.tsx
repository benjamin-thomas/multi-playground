import { Suspense, useDeferredValue, useState } from "react";
import { commitMutation, graphql, useFragment, useLazyLoadQuery, useMutation } from "react-relay";
import { Environment, Network, RecordSource, Store, type FetchFunction } from "relay-runtime";
import type { MutationAbortsUsersQuery } from "./__generated__/MutationAbortsUsersQuery.graphql.ts";
import type { MutationAbortsUserList_query$key } from "./__generated__/MutationAbortsUserList_query.graphql.ts";
import type { MutationAbortsCreateUserMutation } from "./__generated__/MutationAbortsCreateUserMutation.graphql.ts";

// Mutation aborts: the query and the mutation carry the same tag, through
// cacheConfig.metadata. The network layer (fetchGraphQL, the only fetch here)
// keeps the controllers of the queries in flight, per tag; a mutation aborts
// them all. An updater copies the mutation's list into the root, where the
// screen reads it.
//
// Rules learnt the hard way:
// - Only a mutation aborts. Aborting at every query broke scenario 1: Relay
//   dedupes queries, and waited forever for an aborted one that never answers.
// - A set of controllers per tag, not the last one: the query in flight is
//   not always the last one sent.
// - Known hole: a query for another search, aborted by the mutation, is filled
//   by no one. Back to that search, Relay waits for the dead query forever.
//   A query may only be aborted if someone else fills the entry it was meant
//   to fill.

const controllers: Map<string, Set<AbortController>> = new Map();

const fetchGraphQL: FetchFunction = async (operation, variables, cacheConfig) => {
  const ctrl = new AbortController();
  const tag = cacheConfig.metadata?.tag;
  if (typeof tag === "string") {
    const prevCtrls = controllers.get(tag) || new Set();
    if (operation.operationKind === "mutation") { prevCtrls.forEach(ctrl => ctrl.abort()); };
    if (operation.operationKind === "query") {
      const newCtrls: Set<AbortController> = prevCtrls;
      newCtrls.add(ctrl);
      controllers.set(tag, newCtrls);
    };
  }

  return new Promise((resolve, reject) => {
    fetch("http://127.0.0.1:4400/graphql", {
      signal: ctrl.signal,
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ query: operation.text, variables, operationName: operation.name }),
    })
      .then(response => response.json())
      .then(json => resolve(json))
      .catch(err => { if (!ctrl.signal.aborted) reject(err); })
      .finally(() => {
        if (typeof tag === "string")
          controllers.get(tag)?.delete(ctrl);
      });
  });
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
  const data = useLazyLoadQuery<MutationAbortsUsersQuery>(
    graphql`
      query MutationAbortsUsersQuery($search: String!) {
        ...MutationAbortsUserList_query @arguments(search: $search)
      }
    `,
    { search },
    { networkCacheConfig: { metadata: { tag: 'users' } } }
  );
  return <UserList query={data} />;
}

function UserList({ query }: { query: MutationAbortsUserList_query$key; }) {
  const { users } = useFragment(
    graphql`
      fragment MutationAbortsUserList_query on Query @argumentDefinitions(search: { type: "String!" }) {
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
  const [commit, saving] = useMutation<MutationAbortsCreateUserMutation>(graphql`
    mutation MutationAbortsCreateUserMutation($name: String!, $search: String!) {
      createUser(name: $name) {
        query {
          ...MutationAbortsUserList_query @arguments(search: $search)
        }
      }
    }
  `, (environment, config) => commitMutation<MutationAbortsCreateUserMutation>(environment, { ...config, cacheConfig: { metadata: { tag: 'users' } } }),
  );

  const save = () => commit({
    variables: { name, search },
    onCompleted: onClose,
    // The mutation stores its list under client:local:…:createUser(…):query;
    // copy it into the root, under users(search), where the screen reads it.
    updater: (store) => {
      const users = store
        .getRootField("createUser")
        .getLinkedRecord("query")
        .getLinkedRecords("users", { search });

      if (!users) return;
      store.getRoot().setLinkedRecords(users, "users", { search });

    }
  });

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
