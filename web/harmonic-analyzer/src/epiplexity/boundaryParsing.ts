export type ExactRational = Readonly<{
  numerator: bigint;
  denominator: bigint;
  value: number;
  label: string;
}>;

export type UnknownRecord = Record<string, unknown>;

export const MAX_BROWSER_MIDI_VOICES = 15;

export const isRecord = (value: unknown): value is UnknownRecord =>
  typeof value === "object" && value !== null && !Array.isArray(value);

export const canonicalWireJson = (value: unknown): string => {
  if (value === null || typeof value === "boolean" || typeof value === "string") return JSON.stringify(value);
  if (typeof value === "number") return Number.isFinite(value) ? JSON.stringify(value) : "<non-finite>";
  if (Array.isArray(value)) return `[${value.map(canonicalWireJson).join(",")}]`;
  if (isRecord(value)) {
    return `{${Object.keys(value).sort().map((key) => `${JSON.stringify(key)}:${canonicalWireJson(value[key])}`).join(",")}}`;
  }
  return `<unsupported:${typeof value}>`;
};

export const fnv64BytesAttestation = (bytes: Uint8Array): string => {
  let hash = 0xcbf29ce484222325n;
  for (const byte of bytes) {
    hash ^= BigInt(byte);
    hash = BigInt.asUintN(64, hash * 0x100000001b3n);
  }
  return hash.toString(16).padStart(16, "0");
};

export const wireFNV64Attestation = (value: unknown): string =>
  fnv64BytesAttestation(new TextEncoder().encode(canonicalWireJson(value)));

export const addError = (
  errors: string[],
  path: string,
  message: string,
): undefined => {
  errors.push(`${path}: ${message}`);
  return undefined;
};

export const parseString = (
  value: unknown,
  path: string,
  errors: string[],
): string | undefined =>
  typeof value === "string" && value.trim().length > 0
    ? value
    : addError(errors, path, "expected a non-empty string");

export const parseFiniteNumber = (
  value: unknown,
  path: string,
  errors: string[],
): number | undefined =>
  typeof value === "number" && Number.isFinite(value)
    ? value
    : addError(errors, path, "expected a finite number");

export const parseInteger = (
  value: unknown,
  path: string,
  errors: string[],
): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return Number.isSafeInteger(parsed)
    ? parsed
    : addError(errors, path, "expected a safe integer");
};

export const parseNonNegativeInteger = (
  value: unknown,
  path: string,
  errors: string[],
): number | undefined => {
  const parsed = parseInteger(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0
    ? parsed
    : addError(errors, path, "expected a non-negative integer");
};

export const parsePositiveInteger = (
  value: unknown,
  path: string,
  errors: string[],
): number | undefined => {
  const parsed = parseInteger(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed > 0
    ? parsed
    : addError(errors, path, "expected a positive integer");
};

export const parseIntegerText = (
  value: unknown,
  path: string,
  errors: string[],
): bigint | undefined => {
  if (typeof value !== "string" || !/^-?\d+$/.test(value)) {
    return addError(errors, path, "expected an integer encoded as text");
  }
  try {
    return BigInt(value);
  } catch {
    return addError(errors, path, "integer is outside the supported browser range");
  }
};

export const parseRational = (
  value: unknown,
  path: string,
  errors: string[],
): ExactRational | undefined => {
  if (!isRecord(value)) {
    return addError(errors, path, "expected a rational object");
  }
  const numerator = parseIntegerText(value.numerator, `${path}.numerator`, errors);
  const denominator = parseIntegerText(value.denominator, `${path}.denominator`, errors);
  if (numerator === undefined || denominator === undefined) return undefined;
  if (denominator <= 0n) {
    return addError(errors, `${path}.denominator`, "must be positive");
  }
  const numericValue = Number(numerator) / Number(denominator);
  if (!Number.isFinite(numericValue)) {
    return addError(errors, path, "cannot be represented in the browser");
  }
  return {
    numerator,
    denominator,
    value: numericValue,
    label: denominator === 1n ? `${numerator}` : `${numerator}/${denominator}`,
  };
};

export const parseEnum = <const Values extends readonly string[]>(
  value: unknown,
  allowed: Values,
  path: string,
  errors: string[],
): Values[number] | undefined =>
  typeof value === "string" && allowed.includes(value)
    ? (value as Values[number])
    : addError(errors, path, `expected one of ${allowed.join(", ")}`);
