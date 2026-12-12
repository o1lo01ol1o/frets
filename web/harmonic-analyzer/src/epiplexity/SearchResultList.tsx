import { useMemo, useState, type ReactNode } from "react";

export type ResultRenderContext = Readonly<{
  displayIndex: number;
  rankedIndex: number;
  concealed: boolean;
}>;

type SearchResultListProps<Result> = Readonly<{
  searchId: string;
  searchTitle: string;
  results: readonly Result[];
  resultId: (result: Result) => string;
  renderResult: (result: Result, context: ResultRenderContext) => ReactNode;
  onCollapse: () => void;
  onCompareAdjacent?: (first: Result, second: Result) => void;
  onStopComparison?: () => void;
  isComparisonActive?: (first: Result, second: Result) => boolean;
  initiallyBlind?: boolean;
}>;

const shuffledIds = <Result,>(
  results: readonly Result[],
  resultId: (result: Result) => string,
): string[] => {
  const ids = results.map(resultId);
  const randomValues = new Uint32Array(Math.max(1, ids.length));
  window.crypto.getRandomValues(randomValues);
  for (let index = ids.length - 1; index > 0; index -= 1) {
    const swapIndex = (randomValues[index] ?? 0) % (index + 1);
    const current = ids[index];
    const replacement = ids[swapIndex];
    if (current !== undefined && replacement !== undefined) {
      ids[index] = replacement;
      ids[swapIndex] = current;
    }
  }
  return ids;
};

export const SearchResultList = <Result,>({
  searchId,
  searchTitle,
  results,
  resultId,
  renderResult,
  onCollapse,
  onCompareAdjacent,
  onStopComparison,
  isComparisonActive,
  initiallyBlind = false,
}: SearchResultListProps<Result>) => {
  const [expanded, setExpanded] = useState(false);
  const [blind, setBlind] = useState(initiallyBlind);
  const [revealed, setRevealed] = useState(!initiallyBlind);
  const [blindIds, setBlindIds] = useState<string[]>(() =>
    initiallyBlind ? shuffledIds(results, resultId) : results.map(resultId));
  const resultsId = `${searchId}-results`;
  const byId = useMemo(
    () => new Map(results.map((result) => [resultId(result), result] as const)),
    [resultId, results],
  );
  const displayed = blind
    ? blindIds.map((id) => byId.get(id)).filter((result): result is Result => result !== undefined)
    : results;

  const toggleExpanded = (): void => {
    if (expanded) onCollapse();
    setExpanded((current) => !current);
  };

  const setBlindMode = (next: boolean): void => {
    onCollapse();
    setBlind(next);
    setRevealed(!next);
    if (next) setBlindIds(shuffledIds(results, resultId));
  };

  return (
    <>
      <button
        type="button"
        className="rhythm-search__toggle"
        aria-expanded={expanded}
        aria-controls={resultsId}
        onClick={toggleExpanded}
      >
        {expanded ? "Hide results" : `Show ${results.length} results`}
      </button>

      {expanded && (
        <div id={resultsId} className="lab-results">
          <div className="lab-results__tools" aria-label={`${searchTitle} listening controls`}>
            <label className="lab-results__blind-toggle">
              <input
                type="checkbox"
                checked={blind}
                onChange={(event) => setBlindMode(event.currentTarget.checked)}
              />
              Blind result order
            </label>
            {blind && (
              <>
                <button
                  type="button"
                  className="lab-button lab-button--quiet"
                  onClick={() => {
                    setBlindIds(shuffledIds(results, resultId));
                    setRevealed(false);
                    onCollapse();
                  }}
                >
                  Shuffle blind order
                </button>
                <button
                  type="button"
                  className="lab-button lab-button--quiet"
                  aria-pressed={revealed}
                  onClick={() => setRevealed((current) => {
                    const next = !current;
                    if (!next) onCollapse();
                    return next;
                  })}
                >
                  {revealed ? "Hide scores" : "Reveal scores"}
                </button>
              </>
            )}
          </div>
          <p className="lab-results__status" role="status" aria-live="polite">
            {blind && !revealed
              ? "Scores and empirical positions are hidden. Listen before revealing them."
              : "Empirical positions and scores are visible."}
          </p>

          {onCompareAdjacent && (!blind || revealed) && (
            <fieldset className="lab-adjacent-comparisons">
              <legend>Compare adjacent strata A/B</legend>
              <div>
                {results.slice(0, -1).map((first, index) => {
                  const second = results[index + 1];
                  if (second === undefined) return null;
                  const active = isComparisonActive?.(first, second) ?? false;
                  return (
                    <button
                      key={`${resultId(first)}-${resultId(second)}`}
                      type="button"
                      aria-pressed={active}
                      aria-label={active && onStopComparison
                        ? `Stop adjacent A/B comparison ${index + 1} and ${index + 2}`
                        : `Compare adjacent strata ${index + 1} and ${index + 2}`}
                      disabled={active && !onStopComparison}
                      onClick={() => active && onStopComparison
                        ? onStopComparison()
                        : onCompareAdjacent(first, second)}
                    >
                      {active && onStopComparison ? "Stop " : ""}{index + 1} ↔ {index + 2}
                    </button>
                  );
                })}
              </div>
            </fieldset>
          )}

          <ol className="rhythm-result-list" aria-label={`${searchTitle} results`}>
            {displayed.map((result, displayIndex) => {
              const rankedIndex = results.findIndex(
                (candidate) => resultId(candidate) === resultId(result),
              );
              return (
                <li key={resultId(result)}>
                  {renderResult(result, {
                    displayIndex,
                    rankedIndex,
                    concealed: blind && !revealed,
                  })}
                </li>
              );
            })}
          </ol>
        </div>
      )}
    </>
  );
};
