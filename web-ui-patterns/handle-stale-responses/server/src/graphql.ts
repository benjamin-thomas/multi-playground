import { readFileSync } from "node:fs"
import { buildSchema, graphql, type ExecutionResult } from "graphql"
import { createUser, searchUsers } from "./store.ts"

const schema = buildSchema(readFileSync(new URL("./schema.graphql", import.meta.url), "utf8"))

const queryRoot = {
  users: ({ search }: { search?: string | null }) => searchUsers(search),
}

const rootValue = {
  ...queryRoot,
  createUser: ({ name }: { name: string }) => ({ user: createUser(name), query: queryRoot }),
}

export function runGraphQL(body: {
  query: string
  variables?: Record<string, unknown>
  operationName?: string
}): Promise<ExecutionResult> {
  return graphql({
    schema,
    source: body.query,
    rootValue,
    variableValues: body.variables,
    operationName: body.operationName,
  })
}
