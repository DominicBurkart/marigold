//! Join between the node ids of [`crate::marigold_node_ids`] and the segments of a
//! [`SourceMap`].
//!
//! Telemetry names a node of a Marigold program by its [`NodeId`]; a profiler, a rustc
//! diagnostic or a viewer names a place in the generated Rust. [`NodeJoin`] connects the two
//! directions for one program: from a node id to the generated code that implements it and the
//! Marigold source it came from, and from a segment (or a byte of generated code) back to the
//! node.
//!
//! The join works on the map of [`crate::marigold_generate`] and, with the `otel` feature, on
//! the map of `marigold_generate_instrumented`. The first locates the nodes in the
//! code that a program without telemetry runs; the second locates them in the code that
//! carries the ids. The nested segments of both maps are the same parts of the source, so a
//! node resolves to the same source slice in both.
//!
//! # What a node resolves to
//!
//! `expr_index` and the chain position (`ordinal`) of a node select a statement-level segment
//! and one of its parts:
//!
//! | node | segments | [`Precision`] |
//! |---|---|---|
//! | input (`range(0, 3)`, `read_file(..)`, `select_all(..)`, the `x` of `x.map(f)`) | the input part | `Exact` |
//! | stream function (`map(f)`, ...) | the part of that function | `Exact` |
//! | output `write_file(..)` | the two parts around the stream, prefix first | `Exact` |
//! | output `return` | the statement (`return` generates no code of its own) | `Statement` |
//! | stream variable declaration | the declaration (not the runner task) | `Exact` |
//!
//! `Exact` means the same range, not the same text: a node and a part that cover the same bytes
//! join exactly even if an edit replaced `map(f)` by `map(g)`. A declaration node may extend past
//! its segment (its range includes the blank space after the declaration), so for it `Exact`
//! means the same start and an end from the end of the statement up to the start of the next
//! statement. That makes three ways for a stale map to join `Exact` without matching the node's
//! text: the same range with other text, a longer declaration whose end falls in the blank gap
//! that the map has before its next statement, and a declaration after the last statement (its
//! end is not bounded).
//!
//! A node whose part is missing from the map (a map without nested segments, a hand-built map)
//! resolves to the statement if the statement overlaps the node, and to nothing otherwise.
//! The join never invents a range.
//!
//! Nodes and map must come from the same source text and, for instrumented code, from the same
//! id namespace: a node whose id is not one of the nodes given to [`NodeJoin::new`] resolves to
//! nothing, never to a wrong segment.
//!
//! # Adjacency is not the join
//!
//! The join does not read the generated text. A node is matched to a part by the position of
//! its statement (`expr_index`), its ordinal in the chain and the range of its source, so it
//! does not matter where the adapters of the instrumented code sit. In particular a named stream
//! that collects its whole input (`digits.permutations(2)`) reads `digits.get()` before the
//! deferred block that holds its adapters, and a `write_file` has a region on each side of the
//! stream. The bytes of an adapter (`telemetry::instrument(`, `, NodeMeta::new(..)`) belong to
//! no part: they resolve to the enclosing statement, and [`NodeJoin::node_for_generated`] gives
//! `None` for a returning statement and the declaration node for the statement of a stream
//! variable (the declaration owns its statement). The id an adapter carries is in the text, and
//! [`NodeJoin::segments_by_str`] turns it back into the part.
//!
//! # Instrumented code and the id namespace
//!
//! The ids in instrumented code come from `marigold_node_ids(src, &options.id_namespace())`.
//! The namespace is the program name, or `program#discriminator` when a
//! `SiteRegistry` had to tell two `m!` call sites of one program apart; the
//! discriminator comes from the call site, is decided when the macro expands, and is not part of
//! `marigold.program` on a span. A tool that only has the `.marigold` text can therefore not
//! reconstruct it, and neither `marigold emit` nor its JSON exposes node ids. The join gets its
//! namespace from the caller: pass the `CodegenOptions` that generated the
//! code (or take the ids from the code itself). An id of another namespace matches nothing.
//!
//! ```
//! # #[cfg(feature = "otel")] {
//! use marigold_grammar::instrument::CodegenOptions;
//! use marigold_grammar::node_join::NodeJoin;
//! use marigold_grammar::{marigold_generate_instrumented, marigold_node_ids};
//!
//! let src = "range(0, 5).map(double).return";
//! let options = CodegenOptions::new("demo").with_discriminator("ab12");
//! let program = marigold_generate_instrumented(src, &options).unwrap();
//!
//! let nodes = marigold_node_ids(src, &options.id_namespace());
//! let join = NodeJoin::new(&program.map, &nodes);
//! let entry = join.segments(&nodes[1].id).unwrap();
//! let leaf = &program.map.segments()[entry.segments[0]];
//! assert!(program.rust[leaf.generated.end..].contains(nodes[1].id.as_str()));
//!
//! let wrong = marigold_node_ids(src, "demo");
//! assert!(join.segments(&wrong[1].id).is_none());
//! # }
//! ```
//!
//! # Offsets
//!
//! Segment indexes are indexes into [`SourceMap::segments`]. Node ranges and segment sources
//! are byte offsets into the same Marigold text. A declaration node's range can include the
//! blank space after the declaration; its segment never does. A declaration and a `select_all`
//! branch have no adapter, so no span carries the id of a declaration and no node exists for a
//! branch: a branch part resolves, through [`NodeJoin::enclosing_node`], to the `select_all`
//! input. [`crate::source_map::Segment::ident`] names (`returning_stream_0`) are positional and
//! are not a handle on a node across edits; the node id is.

use crate::diagnostics::ByteRange;
use crate::node_ids::{NodeId, NodeInfo, NodeKind};
use crate::source_map::{SegmentKind, SourceMap};
use serde::Serialize;
use std::collections::HashMap;

#[cfg(test)]
thread_local! {
    static JOIN_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
fn count_join_step() {
    JOIN_STEPS.with(|c| c.set(c.get() + 1));
}

#[cfg(test)]
pub(crate) fn reset_join_steps() {
    JOIN_STEPS.with(|c| c.set(0));
}

#[cfg(test)]
pub(crate) fn join_steps() -> usize {
    JOIN_STEPS.with(|c| c.get())
}

/// How closely the segments of a node pin it down.
///
/// Not the same type as [`crate::remap::Precision`], which says how closely a rustc diagnostic
/// could be placed in the Marigold source; this one says whether a node has code of its own in
/// a [`SourceMap`]. Serializes as `"exact"` or `"statement"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum Precision {
    /// The segments are the node's own code.
    Exact,
    /// The node has no code of its own in this map; the segment is the statement that holds it.
    Statement,
}

/// Where a node is in a [`SourceMap`]. Serializes as `{"segments": [..], "precision": ".."}`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct NodeSegments {
    /// Indexes into [`SourceMap::segments`], in generated order: none is repeated, and there
    /// are two for `write_file` (the code before the stream, then the code after it) and one
    /// otherwise.
    pub segments: Vec<usize>,
    /// Whether [`segments`](Self::segments) are the node's own code ([`Precision::Exact`]) or
    /// the statement that holds it ([`Precision::Statement`]).
    pub precision: Precision,
}

/// The join of one program's nodes with its source map. See the [module documentation](self).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NodeJoin {
    map: SourceMap,
    nodes: Vec<NodeInfo>,
    segments_of: Vec<Option<NodeSegments>>,
    by_id: HashMap<String, usize>,
    owner: Vec<Option<usize>>,
    enclosing: Vec<Option<usize>>,
}

fn is_input_kind(kind: SegmentKind) -> bool {
    matches!(
        kind,
        SegmentKind::InputRange
            | SegmentKind::InputReadFile
            | SegmentKind::InputSelectAll
            | SegmentKind::InputVariable
    )
}

fn overlaps(a: ByteRange, b: ByteRange) -> bool {
    a.start < b.end && b.start < a.end || a.start == b.start
}

impl NodeJoin {
    /// Join `nodes` with `map`. Takes time linear in the number of nodes and segments, apart
    /// from one sort of the starts of the top-level segments: O((nodes + segments) log segments).
    ///
    /// ```
    /// use marigold_grammar::node_join::{NodeJoin, Precision};
    /// use marigold_grammar::source_map::SegmentKind;
    /// use marigold_grammar::{marigold_generate, marigold_node_ids};
    ///
    /// let src = "range(0, 5).map(double).write_file(\"o.csv\", csv)";
    /// let program = marigold_generate(src).unwrap();
    /// let nodes = marigold_node_ids(src, "demo");
    /// let join = NodeJoin::new(&program.map, &nodes);
    ///
    /// let map_fn = join.segments(&nodes[1].id).unwrap();
    /// assert_eq!(map_fn.precision, Precision::Exact);
    /// let segment = &program.map.segments()[map_fn.segments[0]];
    /// assert_eq!(segment.kind, SegmentKind::StreamMap);
    /// assert_eq!(segment.source, nodes[1].range);
    ///
    /// let output = join.segments(&nodes[2].id).unwrap();
    /// assert_eq!(output.segments.len(), 2);
    /// assert!(output.segments[0] < output.segments[1]);
    /// ```
    pub fn new(map: &SourceMap, nodes: &[NodeInfo]) -> NodeJoin {
        let segments = map.segments();
        let mut statements: HashMap<usize, usize> = HashMap::new();
        let mut starts: Vec<usize> = Vec::new();
        for (index, segment) in segments.iter().enumerate() {
            #[cfg(test)]
            count_join_step();
            if map.parent(index).is_none() {
                starts.push(segment.source.start);
            }
            let is_stream = matches!(
                segment.kind,
                SegmentKind::StreamVariable
                    | SegmentKind::ReturningStream
                    | SegmentKind::NonReturningStream
            );
            if is_stream && map.parent(index).is_none() {
                statements.entry(segment.expr_index).or_insert(index);
            }
        }
        starts.sort_unstable();
        let mut chains: HashMap<usize, (Vec<usize>, Vec<usize>)> = HashMap::new();
        for (&expr, &statement) in &statements {
            let (mut chain, mut writes) = (Vec::new(), Vec::new());
            for child in map.children(statement) {
                #[cfg(test)]
                count_join_step();
                if segments[child].kind == SegmentKind::OutputWriteFile {
                    writes.push(child);
                } else {
                    chain.push(child);
                }
            }
            chains.insert(expr, (chain, writes));
        }

        let mut segments_of = Vec::with_capacity(nodes.len());
        let mut owner: Vec<Option<usize>> = vec![None; segments.len()];
        for (position, node) in nodes.iter().enumerate() {
            #[cfg(test)]
            count_join_step();
            let found = statements.get(&node.expr_index).map(|&statement| {
                let (chain, writes) = &chains[&node.expr_index];
                let statement_source = segments[statement].source;
                let fallback = || {
                    overlaps(statement_source, node.range).then(|| NodeSegments {
                        segments: vec![statement],
                        precision: Precision::Statement,
                    })
                };
                let exact = |indexes: Vec<usize>| NodeSegments {
                    segments: indexes,
                    precision: Precision::Exact,
                };
                match node.kind {
                    NodeKind::Input | NodeKind::StreamFunction => {
                        let wants_input = node.kind == NodeKind::Input;
                        match chain.get(node.ordinal) {
                            Some(&part)
                                if is_input_kind(segments[part].kind) == wants_input
                                    && segments[part].source == node.range =>
                            {
                                Some(exact(vec![part]))
                            }
                            _ => fallback(),
                        }
                    }
                    NodeKind::Output => {
                        if let [before, after] = writes.as_slice() {
                            if segments[*before].source == node.range
                                && segments[*after].source == node.range
                            {
                                return Some(exact(vec![*before, *after]));
                            }
                        }
                        fallback()
                    }
                    NodeKind::VariableDeclaration => {
                        let next_statement = starts
                            .get(starts.partition_point(|&start| start < statement_source.end))
                            .copied()
                            .unwrap_or(usize::MAX);
                        if segments[statement].kind == SegmentKind::StreamVariable
                            && node.range.start == statement_source.start
                            && node.range.end >= statement_source.end
                            && node.range.end <= next_statement
                        {
                            Some(exact(vec![statement]))
                        } else {
                            fallback()
                        }
                    }
                }
            });
            let found = found.flatten();
            if let Some(found) = &found {
                if found.precision == Precision::Exact {
                    for &index in &found.segments {
                        owner[index] = Some(position);
                    }
                }
            }
            segments_of.push(found);
        }

        let mut declaration_owner: HashMap<usize, usize> = HashMap::new();
        for (position, node) in nodes.iter().enumerate() {
            if node.kind == NodeKind::VariableDeclaration {
                declaration_owner.entry(node.expr_index).or_insert(position);
            }
        }
        let mut enclosing: Vec<Option<usize>> = Vec::with_capacity(segments.len());
        for (index, segment) in segments.iter().enumerate() {
            #[cfg(test)]
            count_join_step();
            let inherited = map.parent(index).and_then(|parent| enclosing[parent]);
            let runner = (segment.kind == SegmentKind::StreamVariableRunner)
                .then(|| declaration_owner.get(&segment.expr_index).copied())
                .flatten();
            enclosing.push(owner[index].or(runner).or(inherited));
        }

        let mut by_id = HashMap::new();
        for (position, node) in nodes.iter().enumerate() {
            by_id
                .entry(node.id.as_str().to_string())
                .or_insert(position);
        }
        NodeJoin {
            map: map.clone(),
            nodes: nodes.to_vec(),
            segments_of,
            by_id,
            owner,
            enclosing,
        }
    }

    /// The nodes this join was built from, in the order they were given.
    pub fn nodes(&self) -> &[NodeInfo] {
        &self.nodes
    }

    /// The segments of the node with this id; `None` for an id that is not one of the
    /// [`nodes`](Self::nodes) and for a node whose statement is not in the map (a declaration
    /// without a stream, a node of another source). To tell the two apart, ask
    /// [`node_by_str`](Self::node_by_str).
    ///
    /// ```
    /// use marigold_grammar::node_join::{NodeJoin, Precision};
    /// use marigold_grammar::{marigold_generate, marigold_node_ids};
    ///
    /// let src = "range(0, 5).return";
    /// let program = marigold_generate(src).unwrap();
    /// let nodes = marigold_node_ids(src, "demo");
    /// let join = NodeJoin::new(&program.map, &nodes);
    ///
    /// let output = join.segments(&nodes[1].id).unwrap();
    /// assert_eq!(output.precision, Precision::Statement);
    /// assert_eq!(output.segments, [0]);
    ///
    /// let other = marigold_node_ids(src, "other");
    /// assert!(join.segments(&other[0].id).is_none());
    /// ```
    pub fn segments(&self, id: &NodeId) -> Option<&NodeSegments> {
        self.segments_by_str(id.as_str())
    }

    /// Like [`segments`](Self::segments), for the text of an id such as the `marigold.node_id`
    /// attribute of a span.
    ///
    /// ```
    /// use marigold_grammar::node_join::NodeJoin;
    /// use marigold_grammar::{marigold_generate, marigold_node_ids};
    ///
    /// let src = "range(0, 5).map(double).return";
    /// let program = marigold_generate(src).unwrap();
    /// let nodes = marigold_node_ids(src, "demo");
    /// let join = NodeJoin::new(&program.map, &nodes);
    ///
    /// let attribute = nodes[1].id.as_str().to_string();
    /// let part = &join.segments_by_str(&attribute).unwrap().segments;
    /// assert_eq!(program.map.segments()[part[0]].source, nodes[1].range);
    /// assert!(join.segments_by_str("mg1-0000000000000000").is_none());
    /// ```
    pub fn segments_by_str(&self, id: &str) -> Option<&NodeSegments> {
        let position = *self.by_id.get(id)?;
        self.segments_of[position].as_ref()
    }

    /// The node with this id, given as the text of an id. `None` for an id that is not one of
    /// the [`nodes`](Self::nodes): a node that is known but has no segment in the map is
    /// `Some` here and `None` in [`segments_by_str`](Self::segments_by_str).
    pub fn node_by_str(&self, id: &str) -> Option<&NodeInfo> {
        self.nodes.get(*self.by_id.get(id)?)
    }

    /// The node whose own code is segment `index`: an [`Precision::Exact`] segment of a node.
    /// `None` for the statement of a returning or non-returning stream (`return` generates no
    /// code of its own), for the parts of a `select_all` argument and for an index out of range.
    /// The statement of a stream variable is the code of its declaration node.
    pub fn node_for_segment(&self, index: usize) -> Option<&NodeInfo> {
        let position = (*self.owner.get(index)?)?;
        self.nodes.get(position)
    }

    /// The node of segment `index` or, failing that, of its closest enclosing segment that has
    /// one: the `select_all` input for the parts of its arguments. A stream variable's runner
    /// belongs to the declaration node, and so does the statement of a stream variable and
    /// everything nested in it that no node owns. `None` for the statement of a returning or
    /// non-returning stream, for glue and for an index out of range.
    pub fn enclosing_node(&self, index: usize) -> Option<&NodeInfo> {
        let position = (*self.enclosing.get(index)?)?;
        self.nodes.get(position)
    }

    /// The node that the byte at `offset` of the generated code belongs to: the node of the
    /// innermost segment that holds it ([`SourceMap::source_for_generated`]), see
    /// [`enclosing_node`](Self::enclosing_node). The offset is into the code of the map this
    /// join was built from; the join keeps its own copy of that map.
    ///
    /// ```
    /// use marigold_grammar::node_join::NodeJoin;
    /// use marigold_grammar::{marigold_generate, marigold_node_ids};
    ///
    /// let src = "range(0, 5).map(double).return";
    /// let program = marigold_generate(src).unwrap();
    /// let nodes = marigold_node_ids(src, "demo");
    /// let join = NodeJoin::new(&program.map, &nodes);
    ///
    /// let at = program.rust.find("iter(0..5)").unwrap();
    /// assert_eq!(join.node_for_generated(at), Some(&nodes[0]));
    /// assert_eq!(join.node_for_generated(0), None);
    /// ```
    pub fn node_for_generated(&self, offset: usize) -> Option<&NodeInfo> {
        let segment = self.map.source_for_generated(offset)?;
        self.enclosing_node(self.map.index_of(segment)?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{marigold_generate, marigold_node_ids};

    fn program(n: usize) -> (crate::source_map::GeneratedProgram, Vec<NodeInfo>) {
        let mut src = String::new();
        for i in 0..n {
            src.push_str(&format!(
                "v{i} = range({i}, {})\nv{i}.map(f).filter(g).return\n",
                i + 9
            ));
        }
        let g = marigold_generate(&src).unwrap();
        let nodes = marigold_node_ids(&src, "demo");
        (g, nodes)
    }

    fn steps(n: usize) -> (usize, usize, usize) {
        let (g, nodes) = program(n);
        reset_join_steps();
        let join = NodeJoin::new(&g.map, &nodes);
        assert!(join.segments(&nodes[0].id).is_some());
        (join_steps(), nodes.len(), g.map.segments().len())
    }

    #[test]
    fn construction_work_is_linear_in_nodes_and_segments() {
        let (small, small_nodes, small_segments) = steps(40);
        let (big, big_nodes, big_segments) = steps(160);
        assert!(
            small >= small_nodes + 2 * small_segments,
            "the counter sees every node and two passes over the segments: {small}"
        );
        assert!(big >= big_nodes + 2 * big_segments, "{big}");
        assert!(
            big <= small * 4 + 64,
            "work grew superlinearly: {small} -> {big}"
        );
        assert!(big <= 4 * (big_nodes + big_segments), "{big}");
    }
}
