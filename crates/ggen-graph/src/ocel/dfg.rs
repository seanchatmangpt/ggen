//! Directly-Follows Graph (DFG) extraction and validation over OCEL-RDF events.
//!
//! Pulls raw `(event, activity, timestamp, case)` tuples out of the OCEL-RDF triplestore
//! via a flat SPARQL `SELECT` (no `COUNT`, no `GROUP BY`, no `FILTER NOT EXISTS` adjacency
//! logic), groups events per case by strict RFC-3339 timestamp ordering, constructs and
//! validates a structural [`wasm4pm_compat::dfg::Dfg`] (since `wasm4pm-contracts` is
//! structure-only and no longer exports `discover_ocel_dfg`), and returns [`DfgEdge`]s.

use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet};

use chrono::{DateTime, FixedOffset};
use oxigraph::model::Term;
use oxigraph::sparql::QueryResults;
use wasm4pm_compat::dfg::{Dfg, DfgEdge as CompatDfgEdge, DfgNode};

use crate::graph::DeterministicGraph;
use crate::GraphError;

/// A single directly-follows edge between two activities, with observed count.
///
/// Mirrors `wasm4pm_compat::models::DFGEdge` field-for-field; kept as a local type so
/// existing callers are unaffected.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfgEdge {
    /// Source activity (the predecessor).
    pub source: String,
    /// Target activity (the immediate successor).
    pub target: String,
    /// Number of times `source` was directly followed by `target`.
    pub frequency: u64,
}

/// Retrieve the raw `(event, activity, timestamp, case)` tuples for the given case
/// qualifier IRI and compute the directly-follows graph over strictly ordered events.
///
/// # Errors
/// Returns a [`GraphError`] if the SPARQL query fails to parse, evaluate, if an event's
/// timestamp is not valid RFC-3339, or if the constructed [`Dfg`] fails structural validation.
pub fn discover_dfg(
    graph: &DeterministicGraph, case_qualifier_iri: &str,
) -> Result<Vec<DfgEdge>, GraphError> {
    let q = format!(
        r"
        PREFIX ocel: <http://www.ocel-standard.org/ns#>
        SELECT ?e ?a ?t ?case WHERE {{
            ?e ocel:activity ?a ;
               ocel:timestamp ?t ;
               <{q}> ?case .
        }}
        ",
        q = case_qualifier_iri
    );

    let results = graph.query(&q)?;

    let mut activities = BTreeSet::new();
    let mut by_case: BTreeMap<String, BTreeMap<DateTime<FixedOffset>, Vec<String>>> =
        BTreeMap::new();

    if let QueryResults::Solutions(solutions) = results {
        for sol in solutions {
            let sol = sol.map_err(|e| GraphError::Serialization(e.to_string()))?;
            let activity = literal_value(sol.get("a"));
            let timestamp = literal_value(sol.get("t"));
            let case = literal_value(sol.get("case"));
            if let (Some(activity), Some(timestamp), Some(case)) = (activity, timestamp, case) {
                let time: DateTime<FixedOffset> = DateTime::parse_from_rfc3339(&timestamp)
                    .map_err(|e| GraphError::Serialization(e.to_string()))?;
                activities.insert(activity.clone());
                by_case
                    .entry(case)
                    .or_default()
                    .entry(time)
                    .or_default()
                    .push(activity);
            }
        }
    }

    if activities.is_empty() {
        return Ok(Vec::new());
    }

    let mut edge_counts: BTreeMap<(String, String), u64> = BTreeMap::new();
    for timeline in by_case.values() {
        let mut buckets = timeline.values();
        let Some(mut prev) = buckets.next() else {
            continue;
        };
        for curr in buckets {
            for src in prev {
                for dst in curr {
                    *edge_counts.entry((src.clone(), dst.clone())).or_insert(0) += 1;
                }
            }
            prev = curr;
        }
    }

    let nodes: Vec<DfgNode> = activities.iter().map(|act| DfgNode::new(act)).collect();
    let compat_edges: Vec<CompatDfgEdge> = edge_counts
        .iter()
        .map(|((src, dst), freq)| CompatDfgEdge::new(src, dst, *freq))
        .collect();
    let dfg = Dfg::new(nodes, compat_edges);
    dfg.validate()
        .map_err(|e| GraphError::Serialization(format!("invalid DFG: {e}")))?;

    let mut edges: Vec<DfgEdge> = dfg
        .edges()
        .iter()
        .map(|e| DfgEdge {
            source: e.source().to_string(),
            target: e.target().to_string(),
            frequency: e.weight().count(),
        })
        .collect();
    edges.sort_by(|a, b| {
        Reverse(a.frequency)
            .cmp(&Reverse(b.frequency))
            .then_with(|| a.source.cmp(&b.source))
            .then_with(|| a.target.cmp(&b.target))
    });
    Ok(edges)
}

fn literal_value(term: Option<&Term>) -> Option<String> {
    match term {
        Some(Term::Literal(l)) => Some(l.value().to_string()),
        Some(Term::NamedNode(n)) => Some(n.as_str().to_string()),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ocel::{EvidenceProjector, OcelEvent, OcelLog, OcelObjectRef};
    use chrono::{TimeZone, Utc};
    use std::collections::HashMap;

    fn ev(id: &str, activity: &str, secs: i64, case: &str) -> OcelEvent {
        OcelEvent {
            id: id.to_string(),
            activity: activity.to_string(),
            timestamp: Utc.timestamp_opt(secs, 0).single().unwrap_or_else(Utc::now),
            objects: vec![OcelObjectRef {
                id: case.to_string(),
                r#type: "case".to_string(),
                qualifier: Some("case".to_string()),
            }],
            attributes: HashMap::new(),
        }
    }

    #[test]
    fn discovers_directly_follows_edges() -> Result<(), GraphError> {
        // Two cases, same A→B→C pattern → DFG edges A→B (2), B→C (2).
        let log = OcelLog {
            objects: vec![],
            events: vec![
                ev("e1", "A", 10, "c1"),
                ev("e2", "B", 20, "c1"),
                ev("e3", "C", 30, "c1"),
                ev("e4", "A", 10, "c2"),
                ev("e5", "B", 20, "c2"),
                ev("e6", "C", 30, "c2"),
            ],
        };
        let graph = DeterministicGraph::new()?;
        EvidenceProjector::project_ocel(&graph, &log)?;

        let qual = "http://www.ocel-standard.org/ns#qualifier_case";
        let edges = discover_dfg(&graph, qual)?;

        let ab = edges.iter().find(|e| e.source == "A" && e.target == "B");
        let bc = edges.iter().find(|e| e.source == "B" && e.target == "C");
        assert!(ab.is_some(), "expected A->B edge, got {edges:?}");
        assert!(bc.is_some(), "expected B->C edge, got {edges:?}");
        assert_eq!(ab.map(|e| e.frequency), Some(2));
        assert_eq!(bc.map(|e| e.frequency), Some(2));
        // No spurious A->C (C does not directly follow A).
        assert!(!edges.iter().any(|e| e.source == "A" && e.target == "C"));
        Ok(())
    }
}
