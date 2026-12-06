# ggen Vue 3 Templates - Quick Reference

**One-Page Cheat Sheet**

## 🎯 Template Selection Matrix

```
Need...                      → Use Template
━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
Simple UI element           → basic-component.tera
Interactive widget          → interactive-component.tera
Form with validation        → form-component.tera
Data grid/table            → data-table.tera
Storybook documentation    → basic-story.tera
Unit tests                 → vitest-component.tera
E2E tests                  → playwright-e2e.tera
State machine              → xstate-machine.tera
Global state               → pinia-store.tera
Reusable logic             → use-composable.tera
Type definitions           → typescript-types.tera
```

## 📋 Common Commands

```bash
# COMPONENTS
ggen generate vue3/components/basic-component.tera \
  --name="CardComponent" \
  --has_header=true \
  --has_footer=true

ggen generate vue3/components/interactive-component.tera \
  --name="ToggleSwitch" \
  --has_interactive_elements=true \
  --has_vueuse=true

ggen generate vue3/components/form-component.tera \
  --name="LoginForm" \
  --fields='[{"name":"email","type":"email","required":true}]'

ggen generate vue3/components/data-table.tera \
  --name="UserTable" \
  --has_search=true \
  --has_pagination=true

# STORIES
ggen generate vue3/stories/basic-story.tera \
  --component_name="CardComponent" \
  --story_category="Components" \
  --has_variants=true

# TESTS
ggen generate vue3/tests/vitest-component.tera \
  --component_name="CardComponent" \
  --has_accessibility=true

ggen generate vue3/tests/playwright-e2e.tera \
  --test_name="CardComponent E2E" \
  --component_name="CardComponent" \
  --has_smoke_tests=true

# STATE MANAGEMENT
ggen generate vue3/machines/xstate-machine.tera \
  --machine_name="form-state-machine" \
  --initial_state="idle"

ggen generate vue3/stores/pinia-store.tera \
  --store_name="user-store" \
  --has_hydration=true

ggen generate vue3/composables/use-composable.tera \
  --composable_name="useAuth" \
  --has_provide=true

# TYPES
ggen generate vue3/types/typescript-types.tera \
  --module_name="User" \
  --has_interfaces=true
```

## 🔑 Essential Variables

### All Templates
- `name` - Component/file name
- `description` - What it does
- `kebab_case`, `pascal_case`, `camel_case` - Auto-generated

### Components
- `has_header` - Include header section
- `has_footer` - Include footer section
- `has_slot` - Use slots for content
- `has_loading_state` - Loading indicator
- `has_error_state` - Error handling
- `has_a11y` / `has_accessibility` - Full ARIA support
- `role` - ARIA role attribute
- `has_interactive_elements` - Buttons, inputs

### Forms
- `fields` - Array of form fields
  ```json
  [
    {
      "name": "email",
      "type": "email",
      "required": true,
      "label": "Email Address",
      "placeholder": "you@example.com"
    }
  ]
  ```

### Stories
- `component_name` - Component to document
- `story_category` - Storybook category
- `has_variants` - Multiple story variants
- `has_interactions` - Play function tests
- `has_mobile_viewport` - Mobile story

### Tests
- `component_name` - Component to test
- `has_smoke_tests` - Basic rendering tests
- `has_accessibility_tests` - A11y validation
- `has_responsive_tests` - Viewport tests
- `has_performance_tests` - Performance metrics

### State Machines
- `machine_name` - Machine identifier
- `initial_state` - Starting state
- `states` - State definitions
  ```json
  [
    {"name": "idle", "description": "Initial state"},
    {"name": "loading", "description": "Fetching data"}
  ]
  ```

### Stores
- `store_name` - Store identifier
- `state` - State variables
  ```json
  [
    {"name": "items", "type": "Item[]", "initial_value": "[]"}
  ]
  ```
- `has_hydration` - localStorage persistence
- `has_loading` - Loading states
- `has_error` - Error handling

## 🎨 Tera Syntax Reference

```tera
{{ variable }}                    # Output variable
{{ variable | filter }}           # Apply filter
{{ variable | default(value='') }} # Default value

{% if condition %}...{% endif %}  # Conditional
{% for item in array %}...{% endfor %} # Loop
{% if not condition %}...{% endif %} # Negation

{%- ... -%}                       # Trim whitespace
```

## 🏷️ Naming Conventions

```
Component:     PascalCase     MyComponent.vue
Story:         PascalCase     MyComponent.stories.ts
Test:          PascalCase     MyComponent.test.ts
E2E:           kebab-case     my-component.spec.ts
Machine:       camelCase      myStateMachine.ts
Store:         kebab-case     my-store.ts
Composable:    camelCase      useMyComposable.ts
Types:         PascalCase     MyTypes.ts
```

## ⚡ Workflow Patterns

### Pattern 1: Component First
```bash
1. ggen generate vue3/components/basic-component.tera
2. ggen generate vue3/stories/basic-story.tera
3. ggen generate vue3/tests/vitest-component.tera
```

### Pattern 2: Type-Driven
```bash
1. ggen generate vue3/types/typescript-types.tera
2. ggen generate vue3/stores/pinia-store.tera
3. ggen generate vue3/components/data-table.tera
4. ggen generate vue3/tests/vitest-component.tera
```

### Pattern 3: State Machine
```bash
1. ggen generate vue3/machines/xstate-machine.tera
2. ggen generate vue3/components/interactive-component.tera
3. ggen generate vue3/tests/vitest-component.tera
4. ggen generate vue3/stories/basic-story.tera
```

## 🎯 Complexity Guide

| Complexity | LOC Range | Dev Time | Best For |
|------------|-----------|----------|----------|
| **Low** | 50-150 | 1-2 hours | Basic UI, types |
| **Medium** | 150-300 | 2-4 hours | Interactive, stores |
| **High** | 300-500 | 4-8 hours | Forms, tables, machines |

## 🔍 Template Metadata

Every template has frontmatter:
```yaml
---
name: "Template Name"
description: "What it does"
category: "component|story|test|machine|store|composable|types"
tags: ["vue3", "typescript", ...]
archetypes: ["presentational", "stateful", ...]
complexity: "low|medium|high"
dependencies: ["vue", "@vueuse/core", ...]
---
```

## 📦 File Locations

```
vendors/ggen/templates/
├── vue3/
│   ├── components/
│   │   ├── basic-component.tera
│   │   ├── interactive-component.tera
│   │   ├── form-component.tera
│   │   └── data-table.tera
│   ├── stories/
│   │   └── basic-story.tera
│   ├── tests/
│   │   ├── vitest-component.tera
│   │   └── playwright-e2e.tera
│   ├── machines/
│   │   └── xstate-machine.tera
│   ├── stores/
│   │   └── pinia-store.tera
│   ├── composables/
│   │   └── use-composable.tera
│   └── types/
│       └── typescript-types.tera
├── template-manifest.json
├── README.md
└── QUICK_REFERENCE.md
```

## 🚀 Pro Tips

1. **Start Simple**: Use `basic-component.tera` first
2. **Test Early**: Generate tests alongside components
3. **Document Always**: Create stories for public APIs
4. **Type Everything**: Use `typescript-types.tera` for domain models
5. **State Wisely**: Choose right state pattern (local/global/machine)
6. **Compose**: Combine templates for complex features
7. **Customize**: All templates support custom variables
8. **Version**: Track template versions in `template-manifest.json`

## 📚 Further Reading

- Full Documentation: `docs/research/ggen-vue-templates.md`
- Template Manifest: `template-manifest.json`
- README: `README.md`

---

**WORKFLOW THEORY CALCULUS 10e1338**
