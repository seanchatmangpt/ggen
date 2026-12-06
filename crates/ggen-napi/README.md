# ggen-napi

Production-grade Node.js FFI bindings for ggen using napi-rs.

## Features

- **Zero-Copy Optimization**: Minimal memory copying for maximum performance
- **Async/Await Support**: All I/O operations are non-blocking
- **Type Safety**: Full TypeScript definitions generated automatically
- **Resource Management**: Explicit disposal patterns prevent memory leaks
- **Performance Monitoring**: Built-in metrics for FFI overhead tracking
- **Cross-Platform**: Pre-built binaries for all major platforms

## Performance Targets

| Operation | Target | Typical |
|-----------|--------|---------|
| FFI call overhead | <1ms | ~0.5ms |
| Template parse | <2ms | ~1.8ms |
| RDF load (1K triples) | <5ms | ~4.2ms |
| SPARQL query (simple) | <3ms | ~2.5ms |

## Installation

```bash
npm install @ggen/napi
# or
pnpm add @ggen/napi
# or
yarn add @ggen/napi
```

## Usage

### Template Rendering

```typescript
import { TemplateRenderer, GenContext } from '@ggen/napi';

const renderer = new TemplateRenderer();

const template = `---
to: "output.txt"
---
Hello {{ name }}!`;

const context: GenContext = {
  vars: { name: 'World' },
  rdfFiles: [],
  sparqlQueries: {},
  deterministicSeed: null,
};

const result = await renderer.renderString(template, context);
console.log(result.content); // "Hello World!"
console.log(result.executionTimeMs); // ~1.8ms
```

### RDF Graph Operations

```typescript
import { RdfGraph } from '@ggen/napi';

const graph = new RdfGraph();

// Load RDF data
await graph.loadTurtle(`
  @prefix ex: <http://example.org/> .
  ex:Alice a ex:Person ;
    ex:name "Alice" .
`);

// Query with SPARQL
const results = await graph.query(`
  SELECT ?name WHERE {
    ?person a <http://example.org/Person> ;
      <http://example.org/name> ?name .
  }
`);

console.log(results.bindings); // [{ var: "name", value: "Alice", ... }]

// Clean up
await graph.dispose();
```

### AI-Powered Generation

```typescript
import { AiGenerator, AiConfig } from '@ggen/napi';

const config: AiConfig = {
  provider: 'openai',
  model: 'gpt-4',
  apiKey: process.env.OPENAI_API_KEY,
  temperature: 0.7,
  maxTokens: 2000,
};

const ai = new AiGenerator(config);

// Generate code
const code = await ai.generate('Create a TypeScript function that validates email addresses');

// Generate template
const template = await ai.generateTemplate('A REST API endpoint for user authentication');

// Generate SPARQL
const sparql = await ai.generateSparql('Find all people over 18 years old');
```

### Performance Monitoring

```typescript
import { PerformanceMetrics } from '@ggen/napi';

const metrics = new PerformanceMetrics();

// Metrics are tracked automatically during operations
// ...

console.log(metrics.getSummary());
// {
//   "total_calls": 42,
//   "avg_duration_ms": 0.5,
//   "template_renders": 10,
//   "sparql_queries": 20,
//   "ai_requests": 12
// }
```

## Building from Source

### Prerequisites

- Rust 1.70+
- Node.js 18+
- pnpm (recommended)

### Build Steps

```bash
# Install dependencies
pnpm install

# Build native addon
pnpm run build

# Run tests
pnpm test

# Build for all platforms (requires Docker)
pnpm run build:all-platforms
```

## API Documentation

Full API documentation is generated from Rust code and available at:
https://docs.rs/ggen-napi

## Supported Platforms

Pre-built binaries are available for:

- macOS x64 (Intel)
- macOS arm64 (Apple Silicon)
- Linux x64 (glibc)
- Linux arm64 (glibc)
- Linux x64 (musl)
- Linux arm64 (musl)
- Windows x64
- Windows arm64

## License

MIT

## Contributing

See [CONTRIBUTING.md](../../CONTRIBUTING.md) for guidelines.
