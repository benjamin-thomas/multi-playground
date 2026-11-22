import { StrictMode } from "react";
import { createRoot } from "react-dom/client";
import { RelayEnvironmentProvider } from "react-relay";
import * as Naive from "./variants/Naive.tsx";
import * as MutationAborts from "./variants/MutationAborts.tsx";
import "../../shared/style.css";

// One file per technique, each with its own network layer and store, picked
// by ?v= in the URL (naive by default):
//   http://127.0.0.1:4404/?v=naive   ?v=mutation-aborts
const variants = { naive: Naive, "mutation-aborts": MutationAborts };
type Variant = keyof typeof variants;

const asked = new URLSearchParams(location.search).get("v");
const current: Variant = asked && asked in variants ? (asked as Variant) : "naive";
const { App, environment } = variants[current];

// Inspect the store from the browser console with
//   relay.getStore().getSource().toJSON()
(window as any).relay = environment;

createRoot(document.getElementById("app")!).render(
  <StrictMode>
    <nav className="variants">
      {Object.keys(variants).map((v) => (
        <a key={v} href={`?v=${v}`} aria-current={v === current ? "page" : undefined}>
          {v}
        </a>
      ))}
    </nav>
    <RelayEnvironmentProvider environment={environment}>
      <App />
    </RelayEnvironmentProvider>
  </StrictMode>,
);
