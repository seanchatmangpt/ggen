/// Template Generation Performance Benchmarks
/// Target: <100ms for template generation
use criterion::{black_box, criterion_group, criterion_main, Criterion, BenchmarkId};
use std::time::Duration;
use std::collections::HashMap;

mod template_mock {
    use std::collections::HashMap;

    #[derive(Debug, Clone)]
    pub struct Template {
        pub content: String,
        pub variables: Vec<String>,
    }

    #[derive(Debug, Clone)]
    pub struct TemplateContext {
        pub data: HashMap<String, String>,
    }

    /// Baseline: String-based template rendering
    pub fn render_baseline(template: &Template, context: &TemplateContext) -> String {
        let mut result = template.content.clone();

        for var in &template.variables {
            if let Some(value) = context.data.get(var) {
                result = result.replace(&format!("{{{{{}}}}}", var), value);
            }
        }

        result
    }

    /// Optimized: Pre-compiled template with zero allocations
    pub struct CompiledTemplate {
        parts: Vec<TemplatePart>,
    }

    #[derive(Debug, Clone)]
    enum TemplatePart {
        Static(String),
        Variable(String),
    }

    impl CompiledTemplate {
        pub fn compile(template: &Template) -> Self {
            let mut parts = Vec::new();
            let mut current = String::new();
            let content = &template.content;
            let mut chars = content.chars().peekable();

            while let Some(ch) = chars.next() {
                if ch == '{' && chars.peek() == Some(&'{') {
                    chars.next(); // consume second '{'

                    // Save current static part
                    if !current.is_empty() {
                        parts.push(TemplatePart::Static(current.clone()));
                        current.clear();
                    }

                    // Extract variable name
                    let mut var_name = String::new();
                    while let Some(ch) = chars.next() {
                        if ch == '}' && chars.peek() == Some(&'}') {
                            chars.next(); // consume second '}'
                            break;
                        }
                        var_name.push(ch);
                    }

                    if !var_name.is_empty() {
                        parts.push(TemplatePart::Variable(var_name));
                    }
                } else {
                    current.push(ch);
                }
            }

            if !current.is_empty() {
                parts.push(TemplatePart::Static(current));
            }

            CompiledTemplate { parts }
        }

        pub fn render(&self, context: &TemplateContext) -> String {
            let mut result = String::with_capacity(1024);

            for part in &self.parts {
                match part {
                    TemplatePart::Static(s) => result.push_str(s),
                    TemplatePart::Variable(var) => {
                        if let Some(value) = context.data.get(var) {
                            result.push_str(value);
                        }
                    }
                }
            }

            result
        }
    }
}

use template_mock::*;

fn create_test_template(var_count: usize) -> Template {
    let mut content = String::from("Start: ");
    let mut variables = Vec::new();

    for i in 0..var_count {
        let var = format!("var{}", i);
        content.push_str(&format!("{{{{{}}}}} ", var));
        variables.push(var);
    }

    content.push_str("End.");

    Template { content, variables }
}

fn create_test_context(var_count: usize) -> TemplateContext {
    let mut data = HashMap::new();
    for i in 0..var_count {
        data.insert(format!("var{}", i), format!("value{}", i));
    }
    TemplateContext { data }
}

fn benchmark_template_baseline(c: &mut Criterion) {
    let mut group = c.benchmark_group("template_baseline");
    group.measurement_time(Duration::from_secs(10));

    for var_count in [5, 10, 20, 50].iter() {
        let template = create_test_template(*var_count);
        let context = create_test_context(*var_count);

        group.bench_with_input(
            BenchmarkId::from_parameter(var_count),
            &(*var_count, &template, &context),
            |b, (_, template, context)| {
                b.iter(|| {
                    let result = render_baseline(black_box(template), black_box(context));
                    black_box(result);
                });
            },
        );
    }

    group.finish();
}

fn benchmark_template_optimized(c: &mut Criterion) {
    let mut group = c.benchmark_group("template_optimized");
    group.measurement_time(Duration::from_secs(10));

    for var_count in [5, 10, 20, 50].iter() {
        let template = create_test_template(*var_count);
        let compiled = CompiledTemplate::compile(&template);
        let context = create_test_context(*var_count);

        group.bench_with_input(
            BenchmarkId::from_parameter(var_count),
            &(*var_count, &compiled, &context),
            |b, (_, compiled, context)| {
                b.iter(|| {
                    let result = compiled.render(black_box(context));
                    black_box(result);
                });
            },
        );
    }

    group.finish();
}

fn benchmark_template_compilation(c: &mut Criterion) {
    let mut group = c.benchmark_group("template_compilation");

    for var_count in [5, 10, 20, 50].iter() {
        let template = create_test_template(*var_count);

        group.bench_with_input(
            BenchmarkId::from_parameter(var_count),
            &template,
            |b, template| {
                b.iter(|| {
                    let compiled = CompiledTemplate::compile(black_box(template));
                    black_box(compiled);
                });
            },
        );
    }

    group.finish();
}

fn benchmark_end_to_end(c: &mut Criterion) {
    let mut group = c.benchmark_group("template_end_to_end");
    group.measurement_time(Duration::from_secs(10));

    let var_count = 20;
    let template = create_test_template(var_count);
    let context = create_test_context(var_count);

    group.bench_function("baseline_complete", |b| {
        b.iter(|| {
            let result = render_baseline(black_box(&template), black_box(&context));
            black_box(result);
        });
    });

    group.bench_function("optimized_compile_and_render", |b| {
        b.iter(|| {
            let compiled = CompiledTemplate::compile(black_box(&template));
            let result = compiled.render(black_box(&context));
            black_box(result);
        });
    });

    group.bench_function("optimized_reuse_compiled", |b| {
        let compiled = CompiledTemplate::compile(&template);
        b.iter(|| {
            let result = compiled.render(black_box(&context));
            black_box(result);
        });
    });

    group.finish();
}

criterion_group!(
    template_benches,
    benchmark_template_baseline,
    benchmark_template_optimized,
    benchmark_template_compilation,
    benchmark_end_to_end
);

criterion_main!(template_benches);
