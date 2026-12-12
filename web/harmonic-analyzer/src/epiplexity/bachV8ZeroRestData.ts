import rawCorpus from "../generated/bachV8ZeroRestMatched.json";
import { parseBachV8ZeroRestCorpus } from "./bachV8ZeroRestSchema";

export * from "./bachV8ZeroRestSchema";

export const parsedBachV8ZeroRestCorpus = parseBachV8ZeroRestCorpus(rawCorpus as unknown);
