import { createRoot } from "react-dom/client";
import { App as Naive } from "./variants/Naive.tsx";
import { App as Sequence } from "./variants/Sequence.tsx";
import { App as Abort } from "./variants/Abort.tsx";
import { App as Cleanup } from "./variants/Cleanup.tsx";
import { App as TaggedSequence } from "./variants/TaggedSequence.tsx";
import { App as TaggedAbort } from "./variants/TaggedAbort.tsx";
import "../../shared/style.css";

// One file per technique, picked by ?v= in the URL (naive by default):
//   http://127.0.0.1:4403/?v=naive   ?v=sequence   ?v=abort   ...
const variants = {
  naive: Naive,
  sequence: Sequence,
  abort: Abort,
  cleanup: Cleanup,
  "tagged-sequence": TaggedSequence,
  "tagged-abort": TaggedAbort,
};
type Variant = keyof typeof variants;

const asked = new URLSearchParams(location.search).get("v");
const current: Variant = asked && asked in variants ? (asked as Variant) : "naive";
const App = variants[current];

// No StrictMode: in development it runs every effect twice, which doubles the
// requests in the Network tab and in the server log.
createRoot(document.getElementById("app")!).render(
  <>
    <nav className="variants">
      {Object.keys(variants).map((v) => (
        <a key={v} href={`?v=${v}`} aria-current={v === current ? "page" : undefined}>
          {v}
        </a>
      ))}
    </nav>
    <App />
  </>,
);
