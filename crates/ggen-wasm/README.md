# @ggen/web - WebAssembly Bindings for ggen

Production-grade WebAssembly bindings for the ggen graph-aware code generation engine, enabling browser-based RDF processing, template generation, and SPARQL queries.

## Features

- **🚀 Lightweight**: <1MB gzipped (optimized with Brotli compression)
- **⚡ Fast**: Zero-copy data transfer between JS and WASM
- **🔒 Type-safe**: Auto-generated TypeScript definitions
- **🌐 Universal**: Works in browsers, Web Workers, and Node.js
- **📦 Tree-shakeable**: Import only what you need
- **🎯 Modern**: ES modules, async/await, Web APIs

## Installation

```bash
npm install @ggen/web
# or
yarn add @ggen/web
# or
pnpm add @ggen/web
```

## Quick Start

### Browser (ES Modules)

```html
<!DOCTYPE html>
<html>
  <head>
    <script type="module">
      import init, { WasmGgenEngine } from 'https://cdn.jsdelivr.net/npm/@ggen/web@1.2.0/dist/ggen_wasm.js';

      // Initialize WASM module
      await init();

      // Create engine
      const engine = new WasmGgenEngine();

      // Generate from template
      const result = await engine.generate_template(
        'Hello {{name}}!',
        { name: 'WASM' }
      );
      console.log(result); // "Hello WASM!"
    </script>
  </head>
  <body></body>
</html>
```

### Vite/Webpack (Bundler)

```typescript
import init, { WasmGgenEngine } from '@ggen/web';

async function main() {
  // Initialize WASM (call once at app startup)
  await init();

  const engine = new WasmGgenEngine();

  // Template generation
  const template = `
---
to: components/{{name}}.vue
---
<template>
  <div>{{ message }}</div>
</template>
  `;

  const result = await engine.generate_template(template, {
    name: 'HelloWorld',
    message: 'Hello from ggen!'
  });

  console.log(result);
}

main();
```

### Web Worker

```typescript
// worker.ts
import init, { WasmGgenEngine } from '@ggen/web';

let engine: WasmGgenEngine;

self.addEventListener('message', async (e) => {
  if (!engine) {
    await init();
    engine = new WasmGgenEngine();
  }

  const { template, context } = e.data;
  const result = await engine.generate_template(template, context);
  self.postMessage(result);
});
```

```typescript
// main.ts
const worker = new Worker('worker.ts', { type: 'module' });

worker.postMessage({
  template: 'Hello {{name}}!',
  context: { name: 'Worker' }
});

worker.addEventListener('message', (e) => {
  console.log(e.data); // "Hello Worker!"
});
```

## API Reference

### `WasmGgenEngine`

Main engine class for all ggen operations.

#### Constructor

```typescript
const engine = new WasmGgenEngine();
```

#### Methods

##### `generate_template(template: string, context: object): Promise<string>`

Generate code from template with variables.

```typescript
const result = await engine.generate_template(
  '---\nto: output.txt\n---\nHello {{name}}!',
  { name: 'World' }
);
```

##### `parse_rdf(data: string, format: string): Promise<GraphStats>`

Parse RDF data into the graph.

```typescript
const stats = await engine.parse_rdf(`
  @prefix ex: <http://example.org/> .
  ex:alice ex:name "Alice" .
`, 'turtle');

console.log(stats.triples_count); // 1
```

Supported formats: `turtle`, `json-ld`, `n-triples`, `n-quads`

##### `query_sparql(query: string): Promise<QueryResult[]>`

Execute SPARQL query against loaded graph.

```typescript
const results = await engine.query_sparql(
  'SELECT ?name WHERE { ?person ex:name ?name }'
);

console.log(results[0].name.value); // "Alice"
```

##### `add_triple(subject: string, predicate: string, object: string): void`

Add a triple to the graph.

```typescript
engine.add_triple(
  'http://example.org/alice',
  'http://example.org/age',
  '"30"^^http://www.w3.org/2001/XMLSchema#integer'
);
```

##### `export_graph(format: string): Promise<string>`

Export graph to specified format.

```typescript
const turtle = await engine.export_graph('turtle');
console.log(turtle);
```

##### `validate_template(template: string): ValidationResult`

Validate template syntax without rendering.

```typescript
const result = engine.validate_template('Hello {{name}}!');
console.log(result.valid); // true
```

##### `clear(): void`

Clear graph and template cache.

```typescript
engine.clear();
```

##### `get_memory_stats(): MemoryStats`

Get memory usage statistics.

```typescript
const stats = engine.get_memory_stats();
console.log(stats.estimated_bytes);
```

### Utility Functions

##### `calculate_hash(content: string): string`

Calculate SHA256 hash of content.

```typescript
import { calculate_hash } from '@ggen/web';

const hash = calculate_hash('hello');
console.log(hash); // "2cf24dba5fb0a30e..."
```

##### `escape_html(content: string): string`

Escape HTML entities.

```typescript
import { escape_html } from '@ggen/web';

const escaped = escape_html('<script>alert("xss")</script>');
console.log(escaped); // "&lt;script&gt;alert(&quot;xss&quot;)&lt;/script&gt;"
```

## TypeScript Support

Full TypeScript definitions included:

```typescript
import type { WasmGgenEngine, GraphStats, ValidationResult } from '@ggen/web';

const engine: WasmGgenEngine = new WasmGgenEngine();
const stats: GraphStats = await engine.parse_rdf(data, 'turtle');
```

## Performance

### Bundle Size

- **Uncompressed**: ~1.8MB
- **Gzip**: ~850KB
- **Brotli**: ~720KB

### Benchmarks

| Operation | Time | Notes |
|-----------|------|-------|
| Template generation (simple) | ~2ms | 100 variables |
| Template generation (complex) | ~15ms | Loops, conditionals |
| RDF parsing (1000 triples) | ~50ms | Turtle format |
| SPARQL query (1000 triples) | ~10ms | Simple SELECT |
| SPARQL query (complex) | ~80ms | Multiple JOINs |

*Tested on Chrome 120, MacBook Pro M1*

## Optimization Tips

### 1. Lazy Load WASM

```typescript
// Only load WASM when needed
const loadGgen = async () => {
  const { default: init, WasmGgenEngine } = await import('@ggen/web');
  await init();
  return new WasmGgenEngine();
};

button.addEventListener('click', async () => {
  const engine = await loadGgen();
  // Use engine...
});
```

### 2. Use Web Workers for Heavy Operations

```typescript
// Offload RDF parsing to worker thread
const worker = new Worker('ggen-worker.js');
worker.postMessage({ action: 'parse', data: largeRdfData });
```

### 3. Enable Streaming for Large Graphs

```typescript
// Stream large RDF files instead of loading all at once
const response = await fetch('large-graph.ttl');
const reader = response.body.getReader();
// Process chunks...
```

## Browser Support

- ✅ Chrome 87+ (stable)
- ✅ Firefox 89+ (stable)
- ✅ Safari 15+ (stable)
- ✅ Edge 88+ (stable)
- ⚠️ IE 11 (not supported, use polyfills)

## Examples

See [examples/](./examples) directory for more:

- `basic.html` - Simple template generation
- `rdf-viewer.html` - Interactive RDF graph viewer
- `sparql-editor.html` - SPARQL query playground
- `worker.html` - Web Worker integration
- `vite-app/` - Full Vite + Vue 3 app

## Building from Source

```bash
# Install wasm-pack
curl https://rustwasm.github.io/wasm-pack/installer/init.sh -sSf | sh

# Build for web
npm run build

# Optimize bundle size
npm run optimize

# Check size
npm run size:brotli
```

## License

MIT © Sean Chatman

## Links

- [GitHub Repository](https://github.com/seanchatmangpt/ggen)
- [Documentation](https://github.com/seanchatmangpt/ggen/tree/main/docs)
- [Bug Reports](https://github.com/seanchatmangpt/ggen/issues)
- [npm Package](https://www.npmjs.com/package/@ggen/web)
