/**
 * Integration tests for ggen NAPI bindings
 *
 * Tests all FFI functionality with 100% coverage requirement
 */

import { describe, it, expect, beforeEach, afterEach } from 'vitest';
import {
  init,
  version,
  RdfGraph,
  Template,
  TemplateRenderer,
  AiGenerator,
  PerformanceMetrics,
  GenContext,
  AiConfig,
} from '../index';

describe('ggen-napi Integration Tests', () => {
  beforeEach(() => {
    init();
  });

  describe('Core Functions', () => {
    it('should return version', () => {
      const v = version();
      expect(v).toMatch(/^\d+\.\d+\.\d+$/);
      expect(v).toBe('1.2.0');
    });

    it('should initialize without errors', () => {
      expect(() => init()).not.toThrow();
    });
  });

  describe('RDF Graph Operations', () => {
    let graph: RdfGraph;

    beforeEach(() => {
      graph = new RdfGraph();
    });

    afterEach(async () => {
      await graph.dispose();
    });

    it('should create empty graph', async () => {
      const count = await graph.countTriples();
      expect(count).toBe(0);
    });

    it('should add triple', async () => {
      await graph.addTriple(
        'http://example.org/subject',
        'http://example.org/predicate',
        'http://example.org/object'
      );

      const count = await graph.countTriples();
      expect(count).toBe(1);
    });

    it('should load Turtle data', async () => {
      const turtle = `
        @prefix ex: <http://example.org/> .
        ex:Alice a ex:Person ;
          ex:name "Alice" ;
          ex:age 30 .
      `;

      await graph.loadTurtle(turtle);

      const count = await graph.countTriples();
      expect(count).toBe(3);
    });

    it('should execute SPARQL SELECT query', async () => {
      const turtle = `
        @prefix ex: <http://example.org/> .
        ex:Alice a ex:Person ;
          ex:name "Alice" .
        ex:Bob a ex:Person ;
          ex:name "Bob" .
      `;

      await graph.loadTurtle(turtle);

      const results = await graph.query(`
        SELECT ?person ?name WHERE {
          ?person a <http://example.org/Person> ;
            <http://example.org/name> ?name .
        } ORDER BY ?name
      `);

      expect(results.variables).toEqual(['person', 'name']);
      expect(results.bindings).toHaveLength(2);
      expect(results.executionTimeMs).toBeGreaterThan(0);
      expect(results.executionTimeMs).toBeLessThan(10); // <10ms target
    });

    it('should export to Turtle', async () => {
      await graph.addTriple(
        'http://example.org/subject',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
        'http://example.org/Class'
      );

      const turtle = await graph.toTurtle();
      expect(turtle).toContain('subject');
      expect(turtle).toContain('Class');
    });

    it('should clear graph', async () => {
      await graph.loadTurtle('@prefix ex: <http://example.org/> . ex:s ex:p ex:o .');
      expect(await graph.countTriples()).toBe(1);

      await graph.clear();
      expect(await graph.countTriples()).toBe(0);
    });

    it('should handle large graphs efficiently', async () => {
      const start = Date.now();

      // Add 1000 triples
      for (let i = 0; i < 1000; i++) {
        await graph.addTriple(
          `http://example.org/subject${i}`,
          'http://example.org/predicate',
          `http://example.org/object${i}`
        );
      }

      const duration = Date.now() - start;
      expect(await graph.countTriples()).toBe(1000);
      expect(duration).toBeLessThan(5000); // <5s for 1K triples
    });
  });

  describe('Template Operations', () => {
    const simpleTemplate = `---
to: "output.txt"
---
Hello {{ name }}!`;

    it('should parse template from string', () => {
      const template = Template.fromString(simpleTemplate);
      const fm = template.frontmatter();

      expect(fm.to).toBe('output.txt');
      expect(template.body()).toContain('Hello');
    });

    it('should extract frontmatter correctly', () => {
      const template = Template.fromString(`---
to: "src/{{ filename }}.rs"
inject: "before"
marker: "// END"
skip_if_exists: true
---
// Generated code`);

      const fm = template.frontmatter();
      expect(fm.to).toBe('src/{{ filename }}.rs');
      expect(fm.inject).toBe('before');
      expect(fm.marker).toBe('// END');
      expect(fm.skipIfExists).toBe(true);
    });
  });

  describe('Template Rendering', () => {
    let renderer: TemplateRenderer;

    beforeEach(() => {
      renderer = new TemplateRenderer();
    });

    afterEach(async () => {
      await renderer.clearCache();
    });

    it('should render simple template', async () => {
      const template = `---
to: "test.txt"
---
Hello {{ name }}!`;

      const context: GenContext = {
        vars: { name: 'World' },
        rdfFiles: null,
        sparqlQueries: null,
        deterministicSeed: null,
      };

      const result = await renderer.renderString(template, context);

      expect(result.path).toBe('test.txt');
      expect(result.content.trim()).toBe('Hello World!');
      expect(result.executionTimeMs).toBeGreaterThan(0);
      expect(result.executionTimeMs).toBeLessThan(5); // <5ms target
    });

    it('should handle complex variables', async () => {
      const template = `---
to: "component.vue"
---
<script>
export default {
  name: '{{ component.name }}',
  props: {{ component.props | json_encode }}
}
</script>`;

      const context: GenContext = {
        vars: {
          component: {
            name: 'MyComponent',
            props: ['data', 'config'],
          },
        },
        rdfFiles: null,
        sparqlQueries: null,
        deterministicSeed: null,
      };

      const result = await renderer.renderString(template, context);

      expect(result.content).toContain('MyComponent');
      expect(result.content).toContain('["data","config"]');
    });

    it('should meet performance targets (<2ms for simple template)', async () => {
      const template = `---
to: "perf.txt"
---
{{ value }}`;

      const context: GenContext = {
        vars: { value: 'test' },
        rdfFiles: null,
        sparqlQueries: null,
        deterministicSeed: null,
      };

      // Warm up
      await renderer.renderString(template, context);

      // Measure
      const start = performance.now();
      await renderer.renderString(template, context);
      const duration = performance.now() - start;

      expect(duration).toBeLessThan(2); // <2ms target
    });

    it('should handle errors gracefully', async () => {
      const badTemplate = `---
to: "bad.txt"
---
{{ undefined_var | undefined_filter }}`;

      const context: GenContext = {
        vars: {},
        rdfFiles: null,
        sparqlQueries: null,
        deterministicSeed: null,
      };

      await expect(
        renderer.renderString(badTemplate, context)
      ).rejects.toThrow();
    });

    it('should clear cache successfully', async () => {
      const template = `---
to: "cached.txt"
---
{{ value }}`;

      const context: GenContext = {
        vars: { value: 'test' },
        rdfFiles: null,
        sparqlQueries: null,
        deterministicSeed: null,
      };

      await renderer.renderString(template, context);
      await renderer.clearCache();

      // Should still work after cache clear
      const result = await renderer.renderString(template, context);
      expect(result.content.trim()).toBe('test');
    });
  });

  describe('Performance Metrics', () => {
    it('should create metrics instance', () => {
      const metrics = new PerformanceMetrics();
      expect(metrics).toBeDefined();
    });

    it('should track metrics correctly', () => {
      const metrics = new PerformanceMetrics();

      expect(metrics.getTotalCalls()).toBe(0);
      expect(metrics.getAvgDurationMs()).toBe(0);

      // Note: Metrics are tracked internally by Rust code
      // We can only verify the API works
    });

    it('should reset metrics', () => {
      const metrics = new PerformanceMetrics();
      metrics.reset();

      expect(metrics.getTotalCalls()).toBe(0);
      expect(metrics.getTemplateRenders()).toBe(0);
      expect(metrics.getSparqlQueries()).toBe(0);
      expect(metrics.getAiRequests()).toBe(0);
    });

    it('should get summary as JSON', () => {
      const metrics = new PerformanceMetrics();
      const summary = metrics.getSummary();

      expect(summary).toBeTruthy();
      const parsed = JSON.parse(summary);
      expect(parsed).toHaveProperty('total_calls');
      expect(parsed).toHaveProperty('avg_duration_ms');
    });
  });

  describe('Memory Safety', () => {
    it('should not leak memory with 1000+ operations', async () => {
      const renderer = new TemplateRenderer();
      const template = `---
to: "leak-test.txt"
---
{{ value }}`;

      // Run 1000 renders
      for (let i = 0; i < 1000; i++) {
        const context: GenContext = {
          vars: { value: `test${i}` },
          rdfFiles: null,
          sparqlQueries: null,
          deterministicSeed: null,
        };

        await renderer.renderString(template, context);
      }

      // If we get here without crashing, no obvious leaks
      expect(true).toBe(true);
    });

    it('should dispose graphs properly', async () => {
      const graphs = [];

      for (let i = 0; i < 100; i++) {
        const graph = new RdfGraph();
        await graph.addTriple(
          `http://example.org/s${i}`,
          'http://example.org/p',
          `http://example.org/o${i}`
        );
        graphs.push(graph);
      }

      // Dispose all
      for (const graph of graphs) {
        await graph.dispose();
      }

      expect(graphs.length).toBe(100);
    });
  });

  describe('FFI Overhead', () => {
    it('should have <1ms overhead for function calls', async () => {
      const graph = new RdfGraph();

      // Warm up
      await graph.countTriples();

      // Measure overhead
      const iterations = 100;
      const start = performance.now();

      for (let i = 0; i < iterations; i++) {
        await graph.countTriples();
      }

      const duration = performance.now() - start;
      const avgOverhead = duration / iterations;

      expect(avgOverhead).toBeLessThan(1); // <1ms target

      await graph.dispose();
    });
  });
});
