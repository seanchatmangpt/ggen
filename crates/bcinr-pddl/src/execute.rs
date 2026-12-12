//! BRCE execution loop: local Horn admission per tape op → OCEL → BLAKE3 receipt.

use crate::error::Pddl8Error;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use wasm4pm_compat::ocel::{
    OCELAttributeValue, OCELEvent, OCELEventAttribute, OCELObject, OCELRelationship, OCELType,
    OCELTypeAttribute, OCEL,
};
use wasm4pm_compat::pddl::{
    Pddl8Domain, Pddl8ExecutionLog, Pddl8ExecutionReceipt, Pddl8GroundAtom, Pddl8Problem,
    Pddl8StepResult, Pddl8Tape, PddlEffect, TemporalExecutionReceipt, TemporalPlan,
};

const MAX_RULE_BODY_ATOMS: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum AtomArgs {
    Zero,
    One(u32),
    Many(Vec<u32>),
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct AtomKey {
    pred: u32,
    args: AtomArgs,
}

/// Deterministic minimal local ground Horn-clause and fact evaluator.
///
/// Evaluates ground facts and definite Horn clauses (`head :- b_1, ..., b_k`)
/// via cycle-safe tabled backward chaining using ordered `BTreeMap`/`BTreeSet`
/// structures so admission decisions are completely deterministic.
#[derive(Debug, Default)]
struct HornKernel {
    pred_ids: BTreeMap<String, BTreeMap<u8, u32>>,
    term_ids: BTreeMap<String, u32>,
    next_pred: u32,
    next_term: u32,
    facts: BTreeSet<AtomKey>,
    rules: BTreeMap<AtomKey, Vec<Vec<AtomKey>>>,
}

impl HornKernel {
    fn new() -> Self {
        Self {
            pred_ids: BTreeMap::new(),
            term_ids: BTreeMap::new(),
            next_pred: 1,
            next_term: 1,
            facts: BTreeSet::new(),
            rules: BTreeMap::new(),
        }
    }

    fn intern_pred(&mut self, name: &str, arity: u8) -> u32 {
        if let Some(&id) = self
            .pred_ids
            .get(name)
            .and_then(|by_arity| by_arity.get(&arity))
        {
            return id;
        }
        let id = self.next_pred;
        self.next_pred += 1;
        self.pred_ids
            .entry(name.to_owned())
            .or_default()
            .insert(arity, id);
        id
    }

    fn intern_term(&mut self, term: &str) -> u32 {
        if let Some(&id) = self.term_ids.get(term) {
            return id;
        }
        let id = self.next_term;
        self.next_term += 1;
        self.term_ids.insert(term.to_owned(), id);
        id
    }

    fn intern_atom(&mut self, pred: &str, args: &[&str]) -> Result<AtomKey, Pddl8Error> {
        let arity = u8::try_from(args.len()).map_err(|_| Pddl8Error::BoundExceeded {
            what: "atom arity",
            limit: u8::MAX as usize,
            got: args.len(),
        })?;
        let pred_id = self.intern_pred(pred, arity);
        let atom_args = match args {
            [] => AtomArgs::Zero,
            [single] => AtomArgs::One(self.intern_term(single)),
            many => AtomArgs::Many(many.iter().map(|a| self.intern_term(a)).collect()),
        };
        Ok(AtomKey {
            pred: pred_id,
            args: atom_args,
        })
    }

    fn lookup_atom(&self, pred: &str, args: &[&str]) -> Option<AtomKey> {
        let arity = u8::try_from(args.len()).ok()?;
        let pred_id = *self.pred_ids.get(pred)?.get(&arity)?;
        let atom_args = match args {
            [] => AtomArgs::Zero,
            [single] => AtomArgs::One(*self.term_ids.get(*single)?),
            many => {
                let mut ids = Vec::with_capacity(many.len());
                for a in many {
                    ids.push(*self.term_ids.get(*a)?);
                }
                AtomArgs::Many(ids)
            }
        };
        Some(AtomKey {
            pred: pred_id,
            args: atom_args,
        })
    }

    fn load_fact(&mut self, pred: &str, args: &[&str]) -> Result<(), Pddl8Error> {
        let key = self.intern_atom(pred, args)?;
        self.facts.insert(key);
        Ok(())
    }

    fn load_rule(
        &mut self, head: (&str, &[&str]), body: &[(&str, &[&str])],
    ) -> Result<(), Pddl8Error> {
        if body.len() > MAX_RULE_BODY_ATOMS {
            return Err(Pddl8Error::BoundExceeded {
                what: "rule body atoms",
                limit: MAX_RULE_BODY_ATOMS,
                got: body.len(),
            });
        }
        let head_key = self.intern_atom(head.0, head.1)?;
        let mut body_keys = Vec::with_capacity(body.len());
        for (pred, args) in body {
            body_keys.push(self.intern_atom(pred, args)?);
        }
        self.rules.entry(head_key).or_default().push(body_keys);
        Ok(())
    }

    fn query(&self, pred: &str, args: &[&str]) -> bool {
        let Some(goal) = self.lookup_atom(pred, args) else {
            return false;
        };
        if self.facts.contains(&goal) {
            return true;
        }
        if self.rules.is_empty() {
            return false;
        }
        let mut visiting = BTreeSet::new();
        let mut proved = BTreeSet::new();
        let mut failed = BTreeSet::new();
        self.prove(&goal, &mut visiting, &mut proved, &mut failed).0
    }

    fn prove(
        &self, goal: &AtomKey, visiting: &mut BTreeSet<AtomKey>, proved: &mut BTreeSet<AtomKey>,
        failed: &mut BTreeSet<AtomKey>,
    ) -> (bool, bool) {
        if self.facts.contains(goal) || proved.contains(goal) {
            return (true, false);
        }
        if failed.contains(goal) {
            return (false, false);
        }
        let Some(bodies) = self.rules.get(goal) else {
            failed.insert(goal.clone());
            return (false, false);
        };
        if !visiting.insert(goal.clone()) {
            return (false, true);
        }

        let mut any_cycle = false;
        for body in bodies {
            let mut body_ok = true;
            let mut body_cycle = false;
            for subgoal in body {
                let (ok, cyc) = self.prove(subgoal, visiting, proved, failed);
                body_cycle |= cyc;
                if !ok {
                    body_ok = false;
                    break;
                }
            }
            if body_ok {
                visiting.remove(goal);
                proved.insert(goal.clone());
                return (true, false);
            }
            any_cycle |= body_cycle;
        }

        visiting.remove(goal);
        if !any_cycle {
            failed.insert(goal.clone());
        }
        (false, any_cycle)
    }
}

struct Ctx {
    kernel: HornKernel,
    epoch: u64,
}

impl Ctx {
    fn new() -> Self {
        Self {
            kernel: HornKernel::new(),
            epoch: 0,
        }
    }

    fn load_ground_atom(&mut self, atom: &Pddl8GroundAtom) {
        let args: Vec<&str> = atom.args.iter().map(String::as_str).collect();
        let _ = self.kernel.load_fact(&atom.pred, &args);
    }

    fn load_may_fire(&mut self, label: &str) {
        let _ = self.kernel.load_fact("may_fire", &[label]);
    }

    fn query_may_fire(&self, label: &str) -> bool {
        self.kernel.query("may_fire", &[label])
    }

    fn load_goal_reached(&mut self) {
        let _ = self.kernel.load_fact("goal_reached", &["__goal__"]);
    }

    fn query_goal_reached(&self) -> bool {
        self.kernel.query("goal_reached", &["__goal__"])
    }

    fn tick_epoch(&mut self) {
        self.epoch += 1;
    }
}

/// Execute a `Pddl8Tape` through the local Horn admission gate.
///
/// Returns `(Pddl8ExecutionLog, Pddl8ExecutionReceipt, OCEL)`.
///
/// `case_id` identifies this execution in the OCEL log.
/// `policy_rules` are `(head_label, [body_labels])` May-fire Horn rules.
/// If empty, every scheduled op is pre-admitted via a fact.
pub fn execute_tape(
    tape: &Pddl8Tape, initial_state: &BTreeSet<Pddl8GroundAtom>, goal: &[Pddl8GroundAtom],
    case_id: &str, policy_rules: &[(&str, Vec<&str>)],
) -> Result<(Pddl8ExecutionLog, Pddl8ExecutionReceipt, OCEL), Pddl8Error> {
    validate_case_id(case_id)?;
    let mut ctx = Ctx::new();

    // Load initial world state
    for atom in initial_state {
        ctx.load_ground_atom(atom);
    }

    // Load policy rules or pre-admit all ops. `may_fire(label)` is a set
    // membership fact keyed on label alone (queried the same way below),
    // so labels are deduplicated before loading.
    if policy_rules.is_empty() {
        let mut loaded_labels = BTreeSet::new();
        for op in &tape.ops {
            if loaded_labels.insert(op.label.as_str()) {
                ctx.load_may_fire(&op.label);
            }
        }
    } else {
        for (i, (head, body)) in policy_rules.iter().enumerate() {
            load_may_fire_rule(&mut ctx, i as u32 + 1, head, body)?;
        }
    }

    let mut chain: [u8; 32] = [0; 32];
    let mut steps = Vec::new();
    let mut state = initial_state.clone();
    let mut ocel_events = Vec::new();

    for op in &tape.ops {
        if !ctx.query_may_fire(&op.label) {
            return Err(Pddl8Error::StepDenied {
                op_index: op.index,
                reason: format!("admission gate denied may_fire({})", op.label),
            });
        }

        // Apply effects
        for add in &op.action.add_effects {
            ctx.load_ground_atom(add);
            state.insert(add.clone());
        }
        for del in &op.action.del_effects {
            state.remove(del);
        }
        ctx.tick_epoch();

        // Receipt chain step. Folds the op's grounded add/del effect labels
        // in (sorted, canonical) alongside label/index/epoch — see
        // FINDING #5: two ops sharing a label/index but with different
        // add_effects/del_effects must not chain-hash identically, or a
        // consumer verifying the receipt cannot detect a mis-grounded or
        // tampered tape.
        let (fp_adds, fp_dels) =
            ground_effects_fingerprint(&op.action.add_effects, &op.action.del_effects);
        let mut h = blake3::Hasher::new();
        h.update(&chain);
        h.update(op.label.as_bytes());
        h.update(&[op.index]);
        h.update(&ctx.epoch.to_le_bytes());
        for a in &fp_adds {
            h.update(b"+");
            h.update(a.as_bytes());
        }
        for d in &fp_dels {
            h.update(b"-");
            h.update(d.as_bytes());
        }
        chain = *h.finalize().as_bytes();
        let hash_hex = hex(&chain);

        steps.push(Pddl8StepResult {
            op_index: op.index,
            label: op.label.clone(),
            admitted: true,
            epoch_after: ctx.epoch,
            receipt_hash: hash_hex.clone(),
        });

        // OCEL event
        let adds_str = op
            .action
            .add_effects
            .iter()
            .map(|a| a.label())
            .collect::<Vec<_>>()
            .join(";");
        let dels_str = op
            .action
            .del_effects
            .iter()
            .map(|a| a.label())
            .collect::<Vec<_>>()
            .join(";");
        ocel_events.push(OCELEvent {
            id: format!("{case_id}-op{}", op.index),
            event_type: "pddl8-step".to_string(),
            time: chrono::Utc::now().fixed_offset(),
            attributes: vec![
                OCELEventAttribute {
                    name: "activity".to_string(),
                    value: OCELAttributeValue::String(op.label.clone()),
                },
                OCELEventAttribute {
                    name: "epoch".to_string(),
                    value: OCELAttributeValue::Integer(ctx.epoch as i64),
                },
                OCELEventAttribute {
                    name: "adds".to_string(),
                    value: OCELAttributeValue::String(adds_str),
                },
                OCELEventAttribute {
                    name: "dels".to_string(),
                    value: OCELAttributeValue::String(dels_str),
                },
                OCELEventAttribute {
                    name: "receipt".to_string(),
                    value: OCELAttributeValue::String(hash_hex),
                },
            ],
            relationships: vec![OCELRelationship {
                object_id: case_id.to_string(),
                qualifier: "case".to_string(),
            }],
        });
    }

    // Goal gate
    let goal_set: BTreeSet<Pddl8GroundAtom> = goal.iter().cloned().collect();
    let goal_atoms_met = goal_set.iter().all(|g| state.contains(g));
    if goal_atoms_met {
        ctx.load_goal_reached();
    }
    let goal_reached = goal_atoms_met && ctx.query_goal_reached();

    let mut h = blake3::Hasher::new();
    h.update(&chain);
    h.update(if goal_reached {
        b"GOAL_MET"
    } else {
        b"GOAL_MISS"
    });
    chain = *h.finalize().as_bytes();
    let final_chain = hex(&chain);

    // Build receipt. `op_labels` folds each op's grounded add/del effect
    // labels in (sorted, canonical) alongside the bare label — see
    // FINDING #5: `plan_root` must be sensitive to what a tape's ops
    // actually do, not merely their label strings.
    let op_labels: Vec<String> = tape
        .ops
        .iter()
        .map(|o| {
            let (adds, dels) =
                ground_effects_fingerprint(&o.action.add_effects, &o.action.del_effects);
            format!("{}|+{}|-{}", o.label, adds.join(","), dels.join(","))
        })
        .collect();
    let init_labels: Vec<String> = initial_state.iter().map(|a| a.label()).collect();
    let goal_labels: Vec<String> = goal.iter().map(|a| a.label()).collect();

    let receipt = Pddl8ExecutionReceipt {
        plan_root: hash_strings(&op_labels),
        state_root: hash_strings(&init_labels),
        goal_root: hash_strings(&goal_labels),
        chain_hash: final_chain.clone(),
        goal_reached,
        step_count: steps.len(),
    };

    let log = Pddl8ExecutionLog {
        steps,
        goal_reached,
        chain_hash: final_chain,
    };

    // OCEL wrapper
    let ocel = OCEL {
        event_types: vec![OCELType {
            name: "pddl8-step".to_string(),
            attributes: vec![
                OCELTypeAttribute {
                    name: "activity".to_string(),
                    value_type: "string".to_string(),
                },
                OCELTypeAttribute {
                    name: "epoch".to_string(),
                    value_type: "integer".to_string(),
                },
                OCELTypeAttribute {
                    name: "adds".to_string(),
                    value_type: "string".to_string(),
                },
                OCELTypeAttribute {
                    name: "dels".to_string(),
                    value_type: "string".to_string(),
                },
                OCELTypeAttribute {
                    name: "receipt".to_string(),
                    value_type: "string".to_string(),
                },
            ],
        }],
        object_types: vec![OCELType {
            name: "plan-case".to_string(),
            attributes: vec![],
        }],
        events: ocel_events,
        objects: vec![OCELObject {
            id: case_id.to_string(),
            object_type: "plan-case".to_string(),
            attributes: vec![],
            relationships: vec![],
        }],
    };

    Ok((log, receipt, ocel))
}

fn load_may_fire_rule(
    ctx: &mut Ctx, _id: u32, head: &str, body: &[&str],
) -> Result<(), Pddl8Error> {
    if body.len() > MAX_RULE_BODY_ATOMS {
        return Err(Pddl8Error::BoundExceeded {
            what: "rule body atoms",
            limit: MAX_RULE_BODY_ATOMS,
            got: body.len(),
        });
    }
    let head_args = [head];
    let body_owned: Vec<[&str; 1]> = body.iter().map(|b| [*b]).collect();
    let body_refs: Vec<(&str, &[&str])> = body_owned
        .iter()
        .map(|args| ("may_fire", args.as_slice()))
        .collect();
    ctx.kernel.load_rule(("may_fire", &head_args), &body_refs)
}

fn hex(b: &[u8; 32]) -> String {
    use std::fmt::Write as _;
    let mut s = String::with_capacity(64);
    for x in b {
        let _ = write!(s, "{x:02x}");
    }
    s
}

fn hash_strings(items: &[String]) -> String {
    let mut h = blake3::Hasher::new();
    for s in items {
        h.update(s.as_bytes());
        h.update(b"\x00");
    }
    h.finalize().to_hex().to_string()
}

/// Sorted add/del ground-atom labels for a `Pddl8GroundAction`'s effects —
/// the canonical, order-independent fingerprint of *what* an op actually
/// does, as distinct from `op.label`/`op.index`, which only identify
/// *which* action ran. Folded into both the per-step chain hash and
/// `plan_root` in `execute_tape` so a tampered/mis-grounded tape (same op
/// labels, different effects) cannot produce an identical receipt.
/// See FINDING #5.
fn ground_effects_fingerprint(
    add_effects: &[Pddl8GroundAtom], del_effects: &[Pddl8GroundAtom],
) -> (Vec<String>, Vec<String>) {
    let mut adds: Vec<String> = add_effects.iter().map(|a| a.label()).collect();
    adds.sort();
    let mut dels: Vec<String> = del_effects.iter().map(|a| a.label()).collect();
    dels.sort();
    (adds, dels)
}

fn validate_case_id(case_id: &str) -> Result<(), Pddl8Error> {
    if case_id.is_empty() || case_id.len() > 64 {
        return Err(Pddl8Error::InvalidCaseId(format!(
            "must be 1-64 chars, got {}",
            case_id.len()
        )));
    }
    for c in case_id.chars() {
        if !matches!(c, 'a'..='z' | 'A'..='Z' | '0'..='9' | '-' | '_') {
            return Err(Pddl8Error::InvalidCaseId(format!(
                "invalid char '{c}'; only [a-zA-Z0-9_-] allowed"
            )));
        }
    }
    Ok(())
}

fn atom_key(pred: &str, args: &[String]) -> String {
    if args.is_empty() {
        pred.to_string()
    } else {
        format!("({} {})", pred, args.join(" "))
    }
}

/// Apply the propositional (add/del) parts of a `PddlEffect` to `state`,
/// substituting schema variables via `subst` and recursing through
/// `Timed`/`Forall`/`When` wrappers. Numeric effects are skipped — this is
/// only used for the post-hoc goal check in `execute_temporal_plan`, which
/// (like its classical-action counterpart above) only tracks propositional
/// atoms, not numeric fluents.
fn apply_pddl_effect_propositional(
    eff: &PddlEffect, subst: &HashMap<&str, &str>, state: &mut BTreeSet<String>,
) {
    use wasm4pm_compat::pddl::Pddl8Atom;
    let ground_args = |args: &[String]| -> Vec<String> {
        args.iter()
            .map(|a| {
                if Pddl8Atom::is_variable(a) {
                    subst
                        .get(a.as_str())
                        .map(|s| s.to_string())
                        .unwrap_or_else(|| a.clone())
                } else {
                    a.clone()
                }
            })
            .collect()
    };
    match eff {
        PddlEffect::Add(a) => {
            state.insert(atom_key(&a.pred, &ground_args(&a.args)));
        }
        PddlEffect::Del(a) => {
            state.remove(&atom_key(&a.pred, &ground_args(&a.args)));
        }
        PddlEffect::Numeric(_) => {}
        PddlEffect::Timed(_, inner) => apply_pddl_effect_propositional(inner, subst, state),
        PddlEffect::Forall { effects, .. } => {
            for e in effects {
                apply_pddl_effect_propositional(e, subst, state);
            }
        }
        PddlEffect::When { effects, .. } => {
            for e in effects {
                apply_pddl_effect_propositional(e, subst, state);
            }
        }
    }
}

/// Same recursion as `apply_pddl_effect_propositional`, but collects the
/// grounded add/del atom labels into separate lists instead of mutating a
/// state set — used by `grounded_effect_labels` to fold effect *content*
/// into receipt hashes. See FINDING #5.
fn collect_pddl_effect_labels(
    eff: &PddlEffect, subst: &HashMap<&str, &str>, adds: &mut Vec<String>, dels: &mut Vec<String>,
) {
    use wasm4pm_compat::pddl::Pddl8Atom;
    let ground_args = |args: &[String]| -> Vec<String> {
        args.iter()
            .map(|a| {
                if Pddl8Atom::is_variable(a) {
                    subst
                        .get(a.as_str())
                        .map(|s| s.to_string())
                        .unwrap_or_else(|| a.clone())
                } else {
                    a.clone()
                }
            })
            .collect()
    };
    match eff {
        PddlEffect::Add(a) => adds.push(atom_key(&a.pred, &ground_args(&a.args))),
        PddlEffect::Del(a) => dels.push(atom_key(&a.pred, &ground_args(&a.args))),
        PddlEffect::Numeric(_) => {}
        PddlEffect::Timed(_, inner) => collect_pddl_effect_labels(inner, subst, adds, dels),
        PddlEffect::Forall { effects, .. } => {
            for e in effects {
                collect_pddl_effect_labels(e, subst, adds, dels);
            }
        }
        PddlEffect::When { effects, .. } => {
            for e in effects {
                collect_pddl_effect_labels(e, subst, adds, dels);
            }
        }
    }
}

/// Ground and sort the add/del effect atom labels a `TemporalPlanStep`
/// actually applies against `domain` — mirrors the state-update grounding
/// logic duplicated in `execute_temporal_plan`/
/// `execute_temporal_plan_instrumented`'s per-step effect-apply blocks
/// below (kept in sync manually; there is no single shared call site).
/// Used to fold "what the op did" (not merely its name/timing) into both
/// `plan_root` and the per-step chain hash, so a plan with the same action
/// names/timings but a domain schema with different effects cannot produce
/// an identical receipt. See FINDING #5.
fn grounded_effect_labels(
    step: &wasm4pm_compat::pddl::TemporalPlanStep, domain: &Pddl8Domain,
) -> (Vec<String>, Vec<String>) {
    let (base_name, parsed_args) = parse_action_label(&step.action_name);
    let mut adds = Vec::new();
    let mut dels = Vec::new();
    if let Some(schema) = domain.actions.iter().find(|a| a.name == base_name) {
        let subst: HashMap<&str, &str> = schema
            .params
            .iter()
            .zip(parsed_args.iter())
            .map(|(p, a)| (p.as_str(), *a))
            .collect();
        for eff in &schema.add_effects {
            let grounded: Vec<String> = eff
                .args
                .iter()
                .map(|a| {
                    subst
                        .get(a.as_str())
                        .map(|&s| s.to_string())
                        .unwrap_or_else(|| a.clone())
                })
                .collect();
            adds.push(atom_key(&eff.pred, &grounded));
        }
        for eff in &schema.del_effects {
            let grounded: Vec<String> = eff
                .args
                .iter()
                .map(|a| {
                    subst
                        .get(a.as_str())
                        .map(|&s| s.to_string())
                        .unwrap_or_else(|| a.clone())
                })
                .collect();
            dels.push(atom_key(&eff.pred, &grounded));
        }
    } else if let Some(da) = domain
        .durative_actions
        .iter()
        .find(|d| d.name == step.action_name)
    {
        let subst: HashMap<&str, &str> = da
            .params
            .iter()
            .map(|(p, _)| p.as_str())
            .zip(step.args.iter().map(|s| s.as_str()))
            .collect();
        for eff in &da.effects {
            collect_pddl_effect_labels(eff, &subst, &mut adds, &mut dels);
        }
    }
    adds.sort();
    dels.sort();
    (adds, dels)
}

fn parse_action_label(label: &str) -> (&str, Vec<&str>) {
    if let Some(i) = label.find('(') {
        let name = &label[..i];
        let rest = label[i + 1..].trim_end_matches(')');
        let args = if rest.is_empty() {
            vec![]
        } else {
            rest.split(',').collect()
        };
        (name, args)
    } else {
        (label, vec![])
    }
}

/// Recompute the rolling BLAKE3 chain over a sequence of temporal plan steps.
///
/// This is the same algorithm used inside `execute_temporal_plan` — call it with
/// the plan steps from a `WorldManufactureReceipt` to independently verify the
/// `plan_chain_hash` field.
pub fn compute_plan_chain(steps: &[wasm4pm_compat::pddl::TemporalPlanStep]) -> String {
    let mut chain = [0u8; 32];
    for step in steps {
        let mut h = blake3::Hasher::new();
        h.update(&chain);
        h.update(step.action_name.as_bytes());
        h.update(&step.start_time.to_bits().to_le_bytes());
        h.update(&step.duration.to_bits().to_le_bytes());
        chain = *h.finalize().as_bytes();
    }
    hex(&chain)
}

/// L3 substage timing for one `execute_temporal_plan_instrumented` call —
/// see `docs/DFCM_BENCHMARK_ANALYSIS.md`'s resolution-ladder section.
///
/// `proof_receipt_build_ns` times the externally-visible per-step BLAKE3
/// chain-extension block that consumes each query's result — the
/// closest observable stand-in for "receipt-building work per step."
#[derive(Debug, Clone, Copy, Default)]
pub struct SubstageNs {
    pub fact_load_ns: u128,
    pub query_ns: u128,
    pub effects_apply_ns: u128,
    pub proof_receipt_build_ns: u128,
    pub trace_build_ns: u128,
}

/// Bench-only instrumented variant of `execute_temporal_plan`, duplicating its logic with
///
/// `Instant::now()` checkpoints around each L3 substage. Exists *only* so DfCM crown-suite benchmarking can attribute admission/replay cost by substage without adding timing overhead to `execute_temporal_plan` itself, which every production caller uses. Keep this in sync with `execute_temporal_plan` if that function's structure changes.
pub fn execute_temporal_plan_instrumented(
    plan: &TemporalPlan, domain: &Pddl8Domain, problem: &Pddl8Problem, case_id: &str,
    policy_rules: &[(&str, Vec<&str>)],
) -> Result<(TemporalExecutionReceipt, OCEL, SubstageNs), Pddl8Error> {
    use blake3::Hasher;
    use std::time::Instant;

    validate_case_id(case_id)?;

    let mut steps = plan.steps.clone();
    // NaN start_time must not panic the comparator; ordering NaN steps as
    // equal keeps the sort total instead of aborting admission.
    steps.sort_by(|a, b| {
        a.start_time
            .partial_cmp(&b.start_time)
            .unwrap_or(std::cmp::Ordering::Equal)
    });

    let mut substage = SubstageNs::default();

    let t_fact_load = Instant::now();
    let mut ctx = Ctx::new();
    if policy_rules.is_empty() {
        // Deduplicate labels before loading — see the dedup comment on the
        // production execute_temporal_plan below for the full rationale.
        let mut loaded_labels = BTreeSet::new();
        for step in &steps {
            if loaded_labels.insert(step.action_name.as_str()) {
                ctx.load_may_fire(&step.action_name);
            }
        }
    } else {
        for (i, (head, body)) in policy_rules.iter().enumerate() {
            load_may_fire_rule(&mut ctx, i as u32 + 1, head, body)?;
        }
    }
    substage.fact_load_ns += t_fact_load.elapsed().as_nanos();

    let mut state: BTreeSet<String> = problem
        .init
        .iter()
        .map(|a| atom_key(&a.pred, &a.args))
        .collect();
    let goal_keys: BTreeSet<String> = problem
        .goal
        .iter()
        .map(|a| atom_key(&a.pred, &a.args))
        .collect();

    let mut plan_hasher = Hasher::new();
    for step in &steps {
        plan_hasher.update(step.start_time.to_bits().to_le_bytes().as_ref());
        plan_hasher.update(step.action_name.as_bytes());
        for arg in &step.args {
            plan_hasher.update(arg.as_bytes());
        }
        // Fold grounded add/del effect labels in — see FINDING #5.
        let (fp_adds, fp_dels) = grounded_effect_labels(step, domain);
        for a in &fp_adds {
            plan_hasher.update(b"+");
            plan_hasher.update(a.as_bytes());
        }
        for d in &fp_dels {
            plan_hasher.update(b"-");
            plan_hasher.update(d.as_bytes());
        }
    }
    let plan_root = hex(plan_hasher.finalize().as_bytes());
    let state_root = hash_strings(
        &problem
            .init
            .iter()
            .map(|a| format!("({} {})", a.pred, a.args.join(" ")))
            .collect::<Vec<_>>(),
    );
    let goal_root = hash_strings(
        &problem
            .goal
            .iter()
            .map(|a| format!("({} {})", a.pred, a.args.join(" ")))
            .collect::<Vec<_>>(),
    );

    let mut chain = [0u8; 32];
    let mut ocel_events = Vec::new();

    for (i, step) in steps.iter().enumerate() {
        let t_query = Instant::now();
        let admitted = ctx.query_may_fire(&step.action_name);
        substage.query_ns += t_query.elapsed().as_nanos();
        if !admitted {
            return Err(Pddl8Error::StepDenied {
                op_index: i as u8,
                reason: format!("admission gate denied may_fire({})", step.action_name),
            });
        }

        let t_effects = Instant::now();
        let (base_name, parsed_args) = parse_action_label(&step.action_name);
        if let Some(schema) = domain.actions.iter().find(|a| a.name == base_name) {
            let subst: HashMap<&str, &str> = schema
                .params
                .iter()
                .zip(parsed_args.iter())
                .map(|(p, a)| (p.as_str(), *a))
                .collect();
            for eff in &schema.add_effects {
                let grounded: Vec<String> = eff
                    .args
                    .iter()
                    .map(|a| {
                        subst
                            .get(a.as_str())
                            .map(|&s| s.to_string())
                            .unwrap_or_else(|| a.clone())
                    })
                    .collect();
                state.insert(atom_key(&eff.pred, &grounded));
            }
            for eff in &schema.del_effects {
                let grounded: Vec<String> = eff
                    .args
                    .iter()
                    .map(|a| {
                        subst
                            .get(a.as_str())
                            .map(|&s| s.to_string())
                            .unwrap_or_else(|| a.clone())
                    })
                    .collect();
                state.remove(&atom_key(&eff.pred, &grounded));
            }
        } else if let Some(da) = domain
            .durative_actions
            .iter()
            .find(|d| d.name == step.action_name)
        {
            let subst: HashMap<&str, &str> = da
                .params
                .iter()
                .map(|(p, _)| p.as_str())
                .zip(step.args.iter().map(|s| s.as_str()))
                .collect();
            for eff in &da.effects {
                apply_pddl_effect_propositional(eff, &subst, &mut state);
            }
        }
        substage.effects_apply_ns += t_effects.elapsed().as_nanos();

        let t_chain = Instant::now();
        let (fp_adds, fp_dels) = grounded_effect_labels(step, domain);
        let mut h = Hasher::new();
        h.update(&chain);
        h.update(step.action_name.as_bytes());
        h.update(&step.start_time.to_bits().to_le_bytes());
        h.update(&step.duration.to_bits().to_le_bytes());
        for a in &fp_adds {
            h.update(b"+");
            h.update(a.as_bytes());
        }
        for d in &fp_dels {
            h.update(b"-");
            h.update(d.as_bytes());
        }
        chain = *h.finalize().as_bytes();
        substage.proof_receipt_build_ns += t_chain.elapsed().as_nanos();

        let t_trace = Instant::now();
        let relationships = step
            .args
            .iter()
            .enumerate()
            .map(|(j, arg)| OCELRelationship {
                object_id: format!("obj:{case_id}:{j}:{arg}"),
                qualifier: "arg".to_string(),
            })
            .collect();
        ocel_events.push(OCELEvent {
            id: format!("{case_id}:temporal:{i}"),
            event_type: "temporal-step".to_string(),
            time: chrono::Utc::now().fixed_offset(),
            attributes: vec![
                OCELEventAttribute {
                    name: "activity".to_string(),
                    value: OCELAttributeValue::String(step.action_name.clone()),
                },
                OCELEventAttribute {
                    name: "duration".to_string(),
                    value: OCELAttributeValue::Float(step.duration),
                },
                OCELEventAttribute {
                    name: "start_time".to_string(),
                    value: OCELAttributeValue::Float(step.start_time),
                },
                OCELEventAttribute {
                    name: "step_index".to_string(),
                    value: OCELAttributeValue::Integer(i as i64),
                },
                OCELEventAttribute {
                    name: "args".to_string(),
                    value: OCELAttributeValue::String(step.args.join(",")),
                },
            ],
            relationships,
        });
        substage.trace_build_ns += t_trace.elapsed().as_nanos();
    }

    let goal_reached = goal_keys.iter().all(|g| state.contains(g));

    let t_final_chain = Instant::now();
    let mut h = Hasher::new();
    h.update(&chain);
    h.update(if goal_reached {
        b"GOAL_MET"
    } else {
        b"GOAL_MISS"
    });
    chain = *h.finalize().as_bytes();
    let chain_hash = hex(&chain);
    substage.proof_receipt_build_ns += t_final_chain.elapsed().as_nanos();

    let makespan = steps
        .iter()
        .map(|s| s.start_time + s.duration)
        .fold(0.0_f64, f64::max);
    let _ = domain;
    let requirements: Vec<String> = vec![];

    let receipt = TemporalExecutionReceipt {
        plan_root,
        state_root,
        goal_root,
        makespan,
        step_count: steps.len(),
        requirements,
        goal_reached,
        chain_hash,
    };

    let t_ocel_objects = Instant::now();
    let mut seen_objects = std::collections::BTreeSet::new();
    let mut objects = Vec::new();
    for step in &steps {
        for (j, arg) in step.args.iter().enumerate() {
            let obj_id = format!("obj:{case_id}:{j}:{arg}");
            if seen_objects.insert(obj_id.clone()) {
                objects.push(OCELObject {
                    id: obj_id,
                    object_type: "pddl-object".to_string(),
                    attributes: vec![],
                    relationships: vec![],
                });
            }
        }
    }
    objects.push(OCELObject {
        id: case_id.to_string(),
        object_type: "plan-case".to_string(),
        attributes: vec![],
        relationships: vec![],
    });

    let ocel = OCEL {
        event_types: vec![OCELType {
            name: "temporal-step".to_string(),
            attributes: vec![
                OCELTypeAttribute {
                    name: "activity".to_string(),
                    value_type: "string".to_string(),
                },
                OCELTypeAttribute {
                    name: "duration".to_string(),
                    value_type: "float".to_string(),
                },
                OCELTypeAttribute {
                    name: "start_time".to_string(),
                    value_type: "float".to_string(),
                },
                OCELTypeAttribute {
                    name: "step_index".to_string(),
                    value_type: "integer".to_string(),
                },
                OCELTypeAttribute {
                    name: "args".to_string(),
                    value_type: "string".to_string(),
                },
            ],
        }],
        object_types: vec![
            OCELType {
                name: "plan-case".to_string(),
                attributes: vec![],
            },
            OCELType {
                name: "pddl-object".to_string(),
                attributes: vec![],
            },
        ],
        events: ocel_events,
        objects,
    };
    substage.trace_build_ns += t_ocel_objects.elapsed().as_nanos();

    Ok((receipt, ocel, substage))
}

/// Execute a temporal plan through the local Horn admission gate + BLAKE3 receipt + OCEL output.
///
/// Mirrors `execute_tape` — every step is checked via `query_may_fire` before it fires.
/// `policy_rules` are `(head_label, [body_labels])` Horn rules. Empty slice = permissive
/// (every unique action name is pre-admitted as a ground fact, identical to today's behavior).
pub fn execute_temporal_plan(
    plan: &TemporalPlan, domain: &Pddl8Domain, problem: &Pddl8Problem, case_id: &str,
    policy_rules: &[(&str, Vec<&str>)],
) -> Result<(TemporalExecutionReceipt, OCEL), Pddl8Error> {
    use blake3::Hasher;

    validate_case_id(case_id)?;

    // Sort steps by start_time
    let mut steps = plan.steps.clone();
    // NaN start_time must not panic the comparator; ordering NaN steps as
    // equal keeps the sort total instead of aborting admission.
    steps.sort_by(|a, b| {
        a.start_time
            .partial_cmp(&b.start_time)
            .unwrap_or(std::cmp::Ordering::Equal)
    });

    // Initialize local Horn admission gate — mirrors execute_tape lines 121-133.
    let mut ctx = Ctx::new();
    if policy_rules.is_empty() {
        // `may_fire(label)` is a set-membership fact keyed on the bare
        // action label alone — queried the same way in the loop below
        // (`ctx.query_may_fire(&step.action_name)`), never by step index
        // or instance identity. Under this existing schema-level admission
        // model, loading the same label once vs. N times cannot change
        // what's provable, so labels are deduplicated before loading.
        let mut loaded_labels = BTreeSet::new();
        for step in &steps {
            if loaded_labels.insert(step.action_name.as_str()) {
                ctx.load_may_fire(&step.action_name);
            }
        }
    } else {
        for (i, (head, body)) in policy_rules.iter().enumerate() {
            load_may_fire_rule(&mut ctx, i as u32 + 1, head, body)?;
        }
    }

    // Build initial state for goal tracking (problem.init atoms are ground — no vars)
    let mut state: BTreeSet<String> = problem
        .init
        .iter()
        .map(|a| atom_key(&a.pred, &a.args))
        .collect();

    // Goal atoms for final check
    let goal_keys: BTreeSet<String> = problem
        .goal
        .iter()
        .map(|a| atom_key(&a.pred, &a.args))
        .collect();

    // Compute plan_root: BLAKE3 over all (start_time, action_name, args,
    // grounded add/del effect labels). Effects are folded in (FINDING #5)
    // so plan_root is sensitive to what each step's domain schema actually
    // does, not merely its name/timing/args — a plan replayed against a
    // domain whose same-named schema has different effects must not root
    // to the same value.
    let mut plan_hasher = Hasher::new();
    for step in &steps {
        plan_hasher.update(step.start_time.to_bits().to_le_bytes().as_ref());
        plan_hasher.update(step.action_name.as_bytes());
        for arg in &step.args {
            plan_hasher.update(arg.as_bytes());
        }
        let (fp_adds, fp_dels) = grounded_effect_labels(step, domain);
        for a in &fp_adds {
            plan_hasher.update(b"+");
            plan_hasher.update(a.as_bytes());
        }
        for d in &fp_dels {
            plan_hasher.update(b"-");
            plan_hasher.update(d.as_bytes());
        }
    }
    let plan_root = hex(plan_hasher.finalize().as_bytes());

    // Compute state_root: BLAKE3 over initial state atoms
    let state_root = hash_strings(
        &problem
            .init
            .iter()
            .map(|a| format!("({} {})", a.pred, a.args.join(" ")))
            .collect::<Vec<_>>(),
    );

    // Compute goal_root: BLAKE3 over goal atoms
    let goal_root = hash_strings(
        &problem
            .goal
            .iter()
            .map(|a| format!("({} {})", a.pred, a.args.join(" ")))
            .collect::<Vec<_>>(),
    );

    // Rolling BLAKE3 chain over plan steps
    let mut chain = [0u8; 32];
    let mut ocel_events = Vec::new();

    for (i, step) in steps.iter().enumerate() {
        // Local Horn admission gate — same contract as execute_tape.
        if !ctx.query_may_fire(&step.action_name) {
            return Err(Pddl8Error::StepDenied {
                op_index: i as u8,
                reason: format!("admission gate denied may_fire({})", step.action_name),
            });
        }

        // Apply action effects to track state for goal verification.
        // Parse the action label ("pick-up(a)" → name "pick-up", args ["a"]) and
        // look up the schema in the domain to ground effects.
        let (base_name, parsed_args) = parse_action_label(&step.action_name);
        if let Some(schema) = domain.actions.iter().find(|a| a.name == base_name) {
            let subst: HashMap<&str, &str> = schema
                .params
                .iter()
                .zip(parsed_args.iter())
                .map(|(p, a)| (p.as_str(), *a))
                .collect();
            for eff in &schema.add_effects {
                let grounded: Vec<String> = eff
                    .args
                    .iter()
                    .map(|a| {
                        subst
                            .get(a.as_str())
                            .map(|&s| s.to_string())
                            .unwrap_or_else(|| a.clone())
                    })
                    .collect();
                state.insert(atom_key(&eff.pred, &grounded));
            }
            for eff in &schema.del_effects {
                let grounded: Vec<String> = eff
                    .args
                    .iter()
                    .map(|a| {
                        subst
                            .get(a.as_str())
                            .map(|&s| s.to_string())
                            .unwrap_or_else(|| a.clone())
                    })
                    .collect();
                state.remove(&atom_key(&eff.pred, &grounded));
            }
        } else if let Some(da) = domain
            .durative_actions
            .iter()
            .find(|d| d.name == step.action_name)
        {
            // Durative-action counterpart of the classical-action branch above.
            // Unlike classical action labels ("pick-up(a)"), `step.action_name`
            // for a durative step is the bare schema name (e.g. "assign-worker")
            // with the bound args in the separate `step.args` field — see
            // `GroundTemporalProblem::find_temporal_plan` / `ground_durative_schema`.
            // Apply all propositional add/del effects (both at-start and
            // at-end, ignoring intra-step timing) so goal checks against
            // durative-action plans see the same final state the planner
            // already verified in `find_temporal_plan`.
            let subst: HashMap<&str, &str> = da
                .params
                .iter()
                .map(|(p, _)| p.as_str())
                .zip(step.args.iter().map(|s| s.as_str()))
                .collect();
            for eff in &da.effects {
                apply_pddl_effect_propositional(eff, &subst, &mut state);
            }
        }

        // Extend chain: BLAKE3(chain || step.action_name || start_time_bits ||
        // duration_bits || grounded add/del effect labels). Effects folded in
        // (FINDING #5) so the chain is sensitive to what this step's domain
        // schema actually does, not merely its name/timing.
        let (fp_adds, fp_dels) = grounded_effect_labels(step, domain);
        let mut h = Hasher::new();
        h.update(&chain);
        h.update(step.action_name.as_bytes());
        h.update(&step.start_time.to_bits().to_le_bytes());
        h.update(&step.duration.to_bits().to_le_bytes());
        for a in &fp_adds {
            h.update(b"+");
            h.update(a.as_bytes());
        }
        for d in &fp_dels {
            h.update(b"-");
            h.update(d.as_bytes());
        }
        chain = *h.finalize().as_bytes();

        // Emit OCEL event for this step
        let relationships = step
            .args
            .iter()
            .enumerate()
            .map(|(j, arg)| OCELRelationship {
                object_id: format!("obj:{case_id}:{j}:{arg}"),
                qualifier: "arg".to_string(),
            })
            .collect();

        ocel_events.push(OCELEvent {
            id: format!("{case_id}:temporal:{i}"),
            event_type: "temporal-step".to_string(),
            time: chrono::Utc::now().fixed_offset(),
            attributes: vec![
                OCELEventAttribute {
                    name: "activity".to_string(),
                    value: OCELAttributeValue::String(step.action_name.clone()),
                },
                OCELEventAttribute {
                    name: "duration".to_string(),
                    value: OCELAttributeValue::Float(step.duration),
                },
                OCELEventAttribute {
                    name: "start_time".to_string(),
                    value: OCELAttributeValue::Float(step.start_time),
                },
                OCELEventAttribute {
                    name: "step_index".to_string(),
                    value: OCELAttributeValue::Integer(i as i64),
                },
                OCELEventAttribute {
                    name: "args".to_string(),
                    value: OCELAttributeValue::String(step.args.join(",")),
                },
            ],
            relationships,
        });
    }

    // Check goal against final state
    let goal_reached = goal_keys.iter().all(|g| state.contains(g));

    // Final chain: include goal verdict (matches execute_tape contract)
    let mut h = Hasher::new();
    h.update(&chain);
    h.update(if goal_reached {
        b"GOAL_MET"
    } else {
        b"GOAL_MISS"
    });
    chain = *h.finalize().as_bytes();
    let chain_hash = hex(&chain);

    let makespan = steps
        .iter()
        .map(|s| s.start_time + s.duration)
        .fold(0.0_f64, f64::max);

    // Pddl8Domain has no requirements field — use empty vec
    let _ = domain;
    let requirements: Vec<String> = vec![];

    let receipt = TemporalExecutionReceipt {
        plan_root,
        state_root,
        goal_root,
        makespan,
        step_count: steps.len(),
        requirements,
        goal_reached,
        chain_hash,
    };

    // Collect unique arg objects
    let mut seen_objects = std::collections::BTreeSet::new();
    let mut objects = Vec::new();
    for step in &steps {
        for (j, arg) in step.args.iter().enumerate() {
            let obj_id = format!("obj:{case_id}:{j}:{arg}");
            if seen_objects.insert(obj_id.clone()) {
                objects.push(OCELObject {
                    id: obj_id,
                    object_type: "pddl-object".to_string(),
                    attributes: vec![],
                    relationships: vec![],
                });
            }
        }
    }
    objects.push(OCELObject {
        id: case_id.to_string(),
        object_type: "plan-case".to_string(),
        attributes: vec![],
        relationships: vec![],
    });

    let ocel = OCEL {
        event_types: vec![OCELType {
            name: "temporal-step".to_string(),
            attributes: vec![
                OCELTypeAttribute {
                    name: "activity".to_string(),
                    value_type: "string".to_string(),
                },
                OCELTypeAttribute {
                    name: "duration".to_string(),
                    value_type: "float".to_string(),
                },
                OCELTypeAttribute {
                    name: "start_time".to_string(),
                    value_type: "float".to_string(),
                },
                OCELTypeAttribute {
                    name: "step_index".to_string(),
                    value_type: "integer".to_string(),
                },
                OCELTypeAttribute {
                    name: "args".to_string(),
                    value_type: "string".to_string(),
                },
            ],
        }],
        object_types: vec![
            OCELType {
                name: "plan-case".to_string(),
                attributes: vec![],
            },
            OCELType {
                name: "pddl-object".to_string(),
                attributes: vec![],
            },
        ],
        events: ocel_events,
        objects,
    };

    Ok((receipt, ocel))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn horn_kernel_fact_and_chaining() {
        let mut ctx = Ctx::new();
        load_may_fire_rule(&mut ctx, 1, "a", &["b", "c"]).unwrap();
        load_may_fire_rule(&mut ctx, 2, "b", &["d"]).unwrap();
        load_may_fire_rule(&mut ctx, 3, "c", &[]).unwrap();
        ctx.load_may_fire("d");

        assert!(ctx.query_may_fire("a"));
        assert!(ctx.query_may_fire("b"));
        assert!(ctx.query_may_fire("c"));
        assert!(ctx.query_may_fire("d"));
        assert!(!ctx.query_may_fire("missing"));
    }

    #[test]
    fn horn_kernel_cycle_terminates_false_and_preserves_alt_path() {
        let mut ctx = Ctx::new();
        load_may_fire_rule(&mut ctx, 1, "x", &["y"]).unwrap();
        load_may_fire_rule(&mut ctx, 2, "y", &["x"]).unwrap();
        assert!(!ctx.query_may_fire("x"));
        assert!(!ctx.query_may_fire("y"));

        // Adding a grounded alternative for y makes both y and x provable.
        load_may_fire_rule(&mut ctx, 3, "y", &[]).unwrap();
        assert!(ctx.query_may_fire("y"));
        assert!(ctx.query_may_fire("x"));
    }

    #[test]
    fn horn_kernel_diamond_with_cycle_does_not_poison_valid_branch() {
        let mut ctx = Ctx::new();
        // Path 1: a -> b -> c -> a (cycle)
        // Path 2: a -> c -> d (fact), where c is reached both under {a,b} and directly under {a}.
        load_may_fire_rule(&mut ctx, 1, "a", &["b"]).unwrap();
        load_may_fire_rule(&mut ctx, 2, "b", &["c"]).unwrap();
        load_may_fire_rule(&mut ctx, 3, "c", &["a"]).unwrap();
        load_may_fire_rule(&mut ctx, 4, "b", &["d"]).unwrap();
        load_may_fire_rule(&mut ctx, 5, "d", &[]).unwrap();
        assert!(ctx.query_may_fire("a"));
    }

    #[test]
    fn horn_kernel_rejects_body_above_eight_atoms() {
        let mut ctx = Ctx::new();
        let body = ["b1", "b2", "b3", "b4", "b5", "b6", "b7", "b8", "b9"];
        let err = load_may_fire_rule(&mut ctx, 1, "head", &body).unwrap_err();
        assert!(matches!(
            err,
            Pddl8Error::BoundExceeded {
                what: "rule body atoms",
                limit: 8,
                got: 9
            }
        ));
    }

    #[test]
    fn horn_kernel_supports_zero_and_multi_arity_facts() {
        let mut kernel = HornKernel::new();
        kernel.load_fact("handempty", &[]).unwrap();
        kernel.load_fact("on", &["a", "b"]).unwrap();

        assert!(kernel.query("handempty", &[]));
        assert!(!kernel.query("handempty", &["a"]));
        assert!(kernel.query("on", &["a", "b"]));
        assert!(!kernel.query("on", &["b", "a"]));
    }
}
