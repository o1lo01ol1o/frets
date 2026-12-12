# The Agda MCP server (lionofjewdah/agda-mcp-server), with the completion and
# forced-recompile patches carried by the agda2hs template in
# ~/Work/multcategory-agda.  `src` is the locked flake input; the patches use
# `--replace-fail`, so a source bump that moves the patched text fails the
# build rather than silently dropping a fix.
{
  buildNpmPackage,
  nodejs_24,
  src,
}:
buildNpmPackage {
  pname = "agda-mcp-server";
  version = "0.6.7";
  inherit src;

  nodejs = nodejs_24;
  npmDepsHash = "sha256-3C5kU810RrmGlvizZ6aacgzSsWm181PN6yuJ7VKBjM0=";

  # Keep the false-green fixes used by the source agda2hs template.
  postPatch = ''
    substituteInPlace src/session/command-completion.ts \
      --replace-fail 'return snapshot.responseCount > 0;' 'if (snapshot.responseCount === 0) return false; return snapshot.sawStatusDone || (snapshot.lastResponseKind != null && TERMINAL_IDLE_RESPONSE_KINDS.has(snapshot.lastResponseKind));'

    substituteInPlace src/session/register-agda-typecheck.ts \
      --replace-fail 'import { PathSandboxError, resolveExistingPathWithinRoot } from "../repo-root.js";' 'import { bustAgdaiCache } from "../agda/agdai-cache.js"; import { PathSandboxError, resolveExistingPathWithinRoot } from "../repo-root.js";'

    FR_SCHEMA=$(printf '    },\n    outputDataSchema: typecheckDataSchema,')
    FR_SCHEMA_NEW=$(printf '      forceRecompile: z.boolean().optional().describe(\n        "If true, delete every .agdai interface artifact for this source file before sending Cmd_load.",\n      ),\n    },\n    outputDataSchema: typecheckDataSchema,')
    substituteInPlace src/session/register-agda-typecheck.ts \
      --replace-fail "$FR_SCHEMA" "$FR_SCHEMA_NEW"

    substituteInPlace src/session/register-agda-typecheck.ts \
      --replace-fail 'callback: async ({ file, profileOptions, commandLineOptions }: { file: string; profileOptions?: string[]; commandLineOptions?: string[] }) =>' 'callback: async ({ file, profileOptions, commandLineOptions, forceRecompile }: { file: string; profileOptions?: string[]; commandLineOptions?: string[]; forceRecompile?: boolean }) =>'

    FR_BUST=$(printf 'const filePath = resolveExistingPathWithinRoot(repoRoot, requestedFilePath);\n        if (forceRecompile) {\n          bustAgdaiCache(filePath, repoRoot);\n        }')
    substituteInPlace src/session/register-agda-typecheck.ts \
      --replace-fail 'const filePath = resolveExistingPathWithinRoot(repoRoot, requestedFilePath);' "$FR_BUST"

    substituteInPlace src/session/register-agda-load-no-metas.ts \
      --replace-fail 'import { PathSandboxError, resolveExistingPathWithinRoot } from "../repo-root.js";' 'import { bustAgdaiCache } from "../agda/agdai-cache.js"; import { PathSandboxError, resolveExistingPathWithinRoot } from "../repo-root.js";'

    FR_SCHEMA_NM=$(printf '      file: z.string().describe(filePathDescription(session.getAgdaVersion() ?? undefined)),\n      forceRecompile: z.boolean().optional().describe(\n        "If true, delete every .agdai interface artifact for this source file before sending Cmd_load_no_metas.",\n      ),')
    substituteInPlace src/session/register-agda-load-no-metas.ts \
      --replace-fail '      file: z.string().describe(filePathDescription(session.getAgdaVersion() ?? undefined)),' "$FR_SCHEMA_NM"

    substituteInPlace src/session/register-agda-load-no-metas.ts \
      --replace-fail 'callback: async ({ file }: { file: string }) =>' 'callback: async ({ file, forceRecompile }: { file: string; forceRecompile?: boolean }) =>'

    FR_BUST_NM=$(printf 'const filePath = resolveExistingPathWithinRoot(repoRoot, requestedFilePath);\n        if (forceRecompile) {\n          bustAgdaiCache(filePath, repoRoot);\n        }')
    substituteInPlace src/session/register-agda-load-no-metas.ts \
      --replace-fail 'const filePath = resolveExistingPathWithinRoot(repoRoot, requestedFilePath);' "$FR_BUST_NM"
  '';

  postInstall = ''
    patchShebangs --build "$out/lib/node_modules/agda-mcp-server/dist/index.js"
    chmod +x "$out/lib/node_modules/agda-mcp-server/dist/index.js"
    ln -sf "../lib/node_modules/agda-mcp-server/dist/index.js" "$out/bin/agda-mcp-server"
  '';
}
