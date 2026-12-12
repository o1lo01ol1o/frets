import React from "react";
import ReactDOM from "react-dom/client";
import { BrowserRouter, Route, Routes } from "react-router-dom";
import App from "./App";
import CompactApp from "./CompactApp";
import RhythmBlendApp from "./RhythmBlendApp";
import EpiplexityLabApp from "./epiplexity/EpiplexityLabApp";
import ModulationLabApp from "./epiplexity/ModulationLabApp";
import StructuralModulationLabApp from "./epiplexity/StructuralModulationLabApp";
import LearnableModulationLabApp from "./epiplexity/LearnableModulationLabApp";
import UnconstrainedTenChordLabApp from "./epiplexity/UnconstrainedTenChordLabApp";
import JointFactorialLabApp from "./epiplexity/JointFactorialLabApp";
import "./styles.css";

const FixedCardinalityRandomLabApp = React.lazy(
  () => import("./epiplexity/FixedCardinalityRandomLabApp"),
);
const BachDurationWindowCemLabApp = React.lazy(
  () => import("./epiplexity/BachDurationWindowCemLabApp"),
);
const BachRecentGenerationsLabApp = React.lazy(
  () => import("./epiplexity/BachRecentGenerationsLabApp"),
);
const BachDirectGenerationsLabApp = React.lazy(
  () => import("./epiplexity/BachDirectGenerationsLabApp"),
);
const BachV8ZeroRestLabApp = React.lazy(
  () => import("./epiplexity/BachV8ZeroRestLabApp"),
);

const container = document.getElementById("root");

if (!container) {
  throw new Error("Root container #root not found");
}

ReactDOM.createRoot(container).render(
  <React.StrictMode>
    <BrowserRouter>
      <Routes>
        <Route path="/compact" element={<CompactApp />} />
        <Route path="/rhythm-blends" element={<RhythmBlendApp />} />
        <Route path="/epiplexity/rhythm" element={<RhythmBlendApp />} />
        <Route path="/epiplexity" element={<EpiplexityLabApp />} />
        <Route path="/epiplexity/modulation" element={<ModulationLabApp />} />
        <Route path="/epiplexity/structural" element={<StructuralModulationLabApp />} />
        <Route path="/epiplexity/learnable-modulation" element={<LearnableModulationLabApp />} />
        <Route path="/epiplexity/ten-chord-bo" element={<UnconstrainedTenChordLabApp />} />
        <Route
          path="/epiplexity/fixed-cardinality-random"
          element={
            <React.Suspense fallback={<main><p role="status">Loading fixed-cardinality experiment…</p></main>}>
              <FixedCardinalityRandomLabApp />
            </React.Suspense>
          }
        />
        <Route path="/epiplexity/bach-cem" element={
          <React.Suspense fallback={<main><p role="status">Loading Bach CEM continuations…</p></main>}>
            <BachDurationWindowCemLabApp />
          </React.Suspense>
        } />
        <Route path="/epiplexity/bach-generations" element={
          <React.Suspense fallback={<main><p role="status">Loading recent Bach generations…</p></main>}>
            <BachRecentGenerationsLabApp />
          </React.Suspense>
        } />
        <Route path="/epiplexity/bach-direct-generations" element={
          <React.Suspense fallback={<main><p role="status">Loading direct-CNN Bach generations…</p></main>}>
            <BachDirectGenerationsLabApp />
          </React.Suspense>
        } />
        <Route path="/epiplexity/bach-v8-zero-rest" element={
          <React.Suspense fallback={<main><p role="status">Loading zero-rest matched Bach cohort…</p></main>}>
            <BachV8ZeroRestLabApp />
          </React.Suspense>
        } />
        <Route path="/epiplexity/factorial" element={<JointFactorialLabApp />} />
        <Route path="/harmony-blends" element={<EpiplexityLabApp />} />
        <Route path="*" element={<App />} />
      </Routes>
    </BrowserRouter>
  </React.StrictMode>
);
