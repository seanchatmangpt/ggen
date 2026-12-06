# Vue 3 Template Index

**Quick access to all Vue 3 templates with usage examples**

## 📦 Template Catalog

### Components (4 templates)

#### 1. basic-component.tera
**Path**: `vue3/components/basic-component.tera`
**Complexity**: Low | **LOC**: ~150 | **Time**: 1-2 hours

Simple presentational components with props, slots, and events.

```bash
ggen generate vue3/components/basic-component.tera \
  --name="InfoCard" \
  --has_header=true \
  --has_footer=true \
  --has_slot=true
```

#### 2. interactive-component.tera
**Path**: `vue3/components/interactive-component.tera`
**Complexity**: Medium | **LOC**: ~400 | **Time**: 2-4 hours

Interactive components with state, loading/error handling, and full accessibility.

```bash
ggen generate vue3/components/interactive-component.tera \
  --name="ToggleSwitch" \
  --has_interactive_elements=true \
  --has_vueuse=true \
  --role="switch"
```

#### 3. form-component.tera
**Path**: `vue3/components/form-component.tera`
**Complexity**: High | **LOC**: ~350 | **Time**: 4-6 hours

Forms with Zod validation, multiple input types, and real-time validation.

```bash
ggen generate vue3/components/form-component.tera \
  --name="ContactForm" \
  --fields='[
    {"name":"email","type":"email","required":true,"label":"Email"},
    {"name":"message","type":"textarea","required":true,"label":"Message"}
  ]'
```

#### 4. data-table.tera
**Path**: `vue3/components/data-table.tera`
**Complexity**: High | **LOC**: ~450 | **Time**: 4-8 hours

Sortable, filterable data tables with pagination and row selection.

```bash
ggen generate vue3/components/data-table.tera \
  --name="ProductTable" \
  --has_search=true \
  --has_pagination=true \
  --has_selection=true \
  --page_size=20
```

### Stories (1 template)

#### 5. basic-story.tera
**Path**: `vue3/stories/basic-story.tera`
**Complexity**: Low | **LOC**: ~200 | **Time**: 1-2 hours

Storybook documentation with controls, variants, and interaction tests.

```bash
ggen generate vue3/stories/basic-story.tera \
  --component_name="InfoCard" \
  --story_category="Components" \
  --has_variants=true \
  --has_interactions=true
```

### Tests (2 templates)

#### 6. vitest-component.tera
**Path**: `vue3/tests/vitest-component.tera`
**Complexity**: Medium | **LOC**: ~300 | **Time**: 2-3 hours

Unit tests with @vue/test-utils covering props, events, and accessibility.

```bash
ggen generate vue3/tests/vitest-component.tera \
  --component_name="InfoCard" \
  --has_accessibility=true \
  --has_loading_state=true
```

#### 7. playwright-e2e.tera
**Path**: `vue3/tests/playwright-e2e.tera`
**Complexity**: Medium | **LOC**: ~350 | **Time**: 2-4 hours

End-to-end tests for Storybook stories with smoke, interaction, and responsive tests.

```bash
ggen generate vue3/tests/playwright-e2e.tera \
  --test_name="InfoCard E2E Tests" \
  --component_name="InfoCard" \
  --story_id="components-infocard--default" \
  --has_smoke_tests=true \
  --has_responsive_tests=true
```

### State Management (3 templates)

#### 8. xstate-machine.tera
**Path**: `vue3/machines/xstate-machine.tera`
**Complexity**: High | **LOC**: ~250 | **Time**: 3-5 hours

XState state machines with TypeScript and Vue composable integration.

```bash
ggen generate vue3/machines/xstate-machine.tera \
  --machine_name="checkout-flow" \
  --initial_state="cart" \
  --states='[
    {"name":"cart","description":"Shopping cart"},
    {"name":"shipping","description":"Shipping details"},
    {"name":"payment","description":"Payment processing"},
    {"name":"confirmation","description":"Order confirmed"}
  ]'
```

#### 9. pinia-store.tera
**Path**: `vue3/stores/pinia-store.tera`
**Complexity**: Medium | **LOC**: ~200 | **Time**: 2-3 hours

Pinia stores with Composition API, async actions, and persistence.

```bash
ggen generate vue3/stores/pinia-store.tera \
  --store_name="user-store" \
  --state='[
    {"name":"currentUser","type":"User | null","initial_value":"null"},
    {"name":"isAuthenticated","type":"boolean","initial_value":"false"}
  ]' \
  --has_hydration=true \
  --has_loading=true
```

#### 10. use-composable.tera
**Path**: `vue3/composables/use-composable.tera`
**Complexity**: Medium | **LOC**: ~150 | **Time**: 1-3 hours

Reusable composition functions with reactive state and lifecycle hooks.

```bash
ggen generate vue3/composables/use-composable.tera \
  --composable_name="useAuth" \
  --state='[
    {"name":"isAuthenticated","type":"boolean","initial_value":"false"}
  ]' \
  --has_provide=true \
  --uses_vueuse=true
```

### Types (1 template)

#### 11. typescript-types.tera
**Path**: `vue3/types/typescript-types.tera`
**Complexity**: Low | **LOC**: ~200 | **Time**: 1-2 hours

TypeScript type definitions with interfaces, guards, and validators.

```bash
ggen generate vue3/types/typescript-types.tera \
  --module_name="User" \
  --has_enums=true \
  --has_interfaces=true \
  --has_guards=true
```

## 🎯 Use Case Matrix

| Need | Template | Complexity |
|------|----------|------------|
| Simple UI element | basic-component | Low |
| Interactive widget | interactive-component | Medium |
| Form with validation | form-component | High |
| Data grid | data-table | High |
| Documentation | basic-story | Low |
| Unit tests | vitest-component | Medium |
| E2E tests | playwright-e2e | Medium |
| Complex workflows | xstate-machine | High |
| Global state | pinia-store | Medium |
| Reusable logic | use-composable | Medium |
| Type safety | typescript-types | Low |

## 📚 Learning Path

1. **Beginner**: basic-component → basic-story → typescript-types
2. **Intermediate**: interactive-component → use-composable → vitest-component
3. **Advanced**: form-component → pinia-store → playwright-e2e
4. **Expert**: data-table → xstate-machine → full integration

## 🔗 Quick Links

- [Full Documentation](../../../docs/research/ggen-vue-templates.md)
- [Quick Reference](../QUICK_REFERENCE.md)
- [README](../README.md)
- [Template Manifest](../template-manifest.json)

---

**Total Templates**: 11 | **Total LOC**: 2,796 | **Categories**: 7
