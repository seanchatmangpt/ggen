#!/usr/bin/env bash
set -euo pipefail

# Build script for ggen-wasm with size optimization
# Target: <1MB gzipped bundle

echo "🦀 Building ggen-wasm for WebAssembly..."

# Ensure wasm-pack is installed
if ! command -v wasm-pack &> /dev/null; then
    echo "❌ wasm-pack not found. Installing..."
    curl https://rustwasm.github.io/wasm-pack/installer/init.sh -sSf | sh
fi

# Ensure wasm-opt is installed (from binaryen)
if ! command -v wasm-opt &> /dev/null; then
    echo "⚠️  wasm-opt not found. Install binaryen for better optimization:"
    echo "   brew install binaryen  # macOS"
    echo "   apt install binaryen   # Ubuntu/Debian"
fi

# Clean previous builds
rm -rf dist dist-bundler dist-nodejs pkg target/wasm32-unknown-unknown

# Build for web (ES modules, default target)
echo "📦 Building for web target..."
wasm-pack build \
  --target web \
  --out-dir dist \
  --release \
  --no-typescript

# Build for bundler (Webpack/Vite)
echo "📦 Building for bundler target..."
wasm-pack build \
  --target bundler \
  --out-dir dist-bundler \
  --release \
  --no-typescript

# Build for Node.js
echo "📦 Building for nodejs target..."
wasm-pack build \
  --target nodejs \
  --out-dir dist-nodejs \
  --release \
  --no-typescript

# Optimize WASM binary with wasm-opt (if available)
if command -v wasm-opt &> /dev/null; then
    echo "⚡ Optimizing WASM binaries with wasm-opt..."

    # Web target
    wasm-opt -Os -o dist/ggen_wasm_bg.wasm.opt dist/ggen_wasm_bg.wasm
    mv dist/ggen_wasm_bg.wasm.opt dist/ggen_wasm_bg.wasm

    # Bundler target
    wasm-opt -Os -o dist-bundler/ggen_wasm_bg.wasm.opt dist-bundler/ggen_wasm_bg.wasm
    mv dist-bundler/ggen_wasm_bg.wasm.opt dist-bundler/ggen_wasm_bg.wasm

    # Node.js target
    wasm-opt -Os -o dist-nodejs/ggen_wasm_bg.wasm.opt dist-nodejs/ggen_wasm_bg.wasm
    mv dist-nodejs/ggen_wasm_bg.wasm.opt dist-nodejs/ggen_wasm_bg.wasm
fi

# Generate TypeScript definitions manually
echo "📝 Generating TypeScript definitions..."
cat > dist/ggen_wasm.d.ts << 'EOF'
/* tslint:disable */
/* eslint-disable */
/**
* Initialize WASM module with panic hook
*/
export function init(): void;
/**
* Main WebAssembly engine for ggen operations
*/
export class WasmGgenEngine {
  free(): void;
  /**
  * Create a new WASM engine instance
  */
  constructor();
  /**
  * Generate code from template with variables
  * @param {string} template
  * @param {any} context
  * @returns {Promise<string>}
  */
  generate_template(template: string, context: any): Promise<string>;
  /**
  * Parse RDF data into the graph
  * @param {string} data
  * @param {string} format
  * @returns {Promise<any>}
  */
  parse_rdf(data: string, format: string): Promise<any>;
  /**
  * Execute SPARQL query against the loaded graph
  * @param {string} query
  * @returns {Promise<any>}
  */
  query_sparql(query: string): Promise<any>;
  /**
  * Add a triple to the graph
  * @param {string} subject
  * @param {string} predicate
  * @param {string} object
  */
  add_triple(subject: string, predicate: string, object: string): void;
  /**
  * Export graph to specified format
  * @param {string} format
  * @returns {Promise<string>}
  */
  export_graph(format: string): Promise<string>;
  /**
  * Validate template syntax without rendering
  * @param {string} template
  * @returns {any}
  */
  validate_template(template: string): any;
  /**
  * Clear the graph and template cache
  */
  clear(): void;
  /**
  * Get memory usage statistics
  * @returns {any}
  */
  get_memory_stats(): any;
}
/**
*/
export class GraphStats {
  free(): void;
}
/**
* Utility function: Calculate SHA256 hash
* @param {string} content
* @returns {string}
*/
export function calculate_hash(content: string): string;
/**
* Utility function: Escape HTML entities
* @param {string} content
* @returns {string}
*/
export function escape_html(content: string): string;
/**
* Check if running in Web Worker context
* @returns {boolean}
*/
export function is_web_worker(): boolean;
/**
* Get global object (window in browser, self in worker)
* @returns {any}
*/
export function get_global(): any;

export type InitInput = RequestInfo | URL | Response | BufferSource | WebAssembly.Module;

export interface InitOutput {
  readonly memory: WebAssembly.Memory;
  readonly init: () => void;
  readonly __wbg_wasmggenengine_free: (a: number) => void;
  readonly wasmggenengine_new: () => number;
  readonly wasmggenengine_generate_template: (a: number, b: number, c: number, d: any) => number;
  readonly wasmggenengine_parse_rdf: (a: number, b: number, c: number, d: number, e: number) => number;
  readonly wasmggenengine_query_sparql: (a: number, b: number, c: number) => number;
  readonly wasmggenengine_add_triple: (a: number, b: number, c: number, d: number, e: number, f: number, g: number) => void;
  readonly wasmggenengine_export_graph: (a: number, b: number, c: number) => number;
  readonly wasmggenengine_validate_template: (a: number, b: number, c: number) => any;
  readonly wasmggenengine_clear: (a: number) => void;
  readonly wasmggenengine_get_memory_stats: (a: number) => any;
  readonly __wbg_graphstats_free: (a: number) => void;
  readonly calculate_hash: (a: number, b: number, c: number) => void;
  readonly escape_html: (a: number, b: number, c: number) => void;
  readonly is_web_worker: () => number;
  readonly get_global: () => any;
}

export type SyncInitInput = BufferSource | WebAssembly.Module;
/**
* Instantiates the given `module`, which can either be bytes or
* a precompiled `WebAssembly.Module`.
*
* @param {SyncInitInput} module
*
* @returns {InitOutput}
*/
export function initSync(module: SyncInitInput): InitOutput;

/**
* If `module_or_path` is {RequestInfo} or {URL}, makes a request and
* for everything else, calls `WebAssembly.instantiate` directly.
*
* @param {InitInput | Promise<InitInput>} module_or_path
*
* @returns {Promise<InitOutput>}
*/
export default function __wbg_init (module_or_path?: InitInput | Promise<InitInput>): Promise<InitOutput>;
EOF

# Copy to other targets
cp dist/ggen_wasm.d.ts dist-bundler/
cp dist/ggen_wasm.d.ts dist-nodejs/

# Measure bundle sizes
echo ""
echo "📊 Bundle Size Report:"
echo "─────────────────────────────────────────"

for target in dist dist-bundler dist-nodejs; do
    if [ -f "$target/ggen_wasm_bg.wasm" ]; then
        size_raw=$(wc -c < "$target/ggen_wasm_bg.wasm" | tr -d ' ')
        size_mb=$(echo "scale=2; $size_raw / 1048576" | bc)

        if command -v gzip &> /dev/null; then
            size_gzip=$(gzip -c "$target/ggen_wasm_bg.wasm" | wc -c | tr -d ' ')
            size_gzip_kb=$(echo "scale=2; $size_gzip / 1024" | bc)
        else
            size_gzip_kb="N/A"
        fi

        if command -v brotli &> /dev/null; then
            size_brotli=$(brotli -c "$target/ggen_wasm_bg.wasm" | wc -c | tr -d ' ')
            size_brotli_kb=$(echo "scale=2; $size_brotli / 1024" | bc)
        else
            size_brotli_kb="N/A"
        fi

        echo "Target: $target"
        echo "  Raw:     ${size_mb} MB"
        echo "  Gzip:    ${size_gzip_kb} KB"
        echo "  Brotli:  ${size_brotli_kb} KB"
        echo ""
    fi
done

echo "─────────────────────────────────────────"

# Check if we met the <1MB gzipped target
if [ "$size_gzip_kb" != "N/A" ]; then
    size_gzip_mb=$(echo "scale=2; $size_gzip_kb / 1024" | bc)
    if (( $(echo "$size_gzip_mb < 1.0" | bc -l) )); then
        echo "✅ SUCCESS: Bundle is under 1MB gzipped target!"
    else
        echo "⚠️  WARNING: Bundle exceeds 1MB gzipped target (${size_gzip_mb}MB)"
    fi
fi

echo ""
echo "✨ Build complete! Outputs:"
echo "   - dist/          (web target for browsers)"
echo "   - dist-bundler/  (bundler target for Webpack/Vite)"
echo "   - dist-nodejs/   (Node.js target)"
