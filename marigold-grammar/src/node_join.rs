//! Join between node ids and source map segments (red stub: not implemented yet).

use crate::node_ids::{NodeId, NodeInfo};
use crate::source_map::SourceMap;

/// How closely the segments of a node pin it down.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Precision {
    /// The segments are the node's own code.
    Exact,
    /// The segment is the statement that holds the node.
    Statement,
}

/// Where a node is in a [`SourceMap`].
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct NodeSegments {
    /// Indexes into [`SourceMap::segments`].
    pub segments: Vec<usize>,
    pub precision: Precision,
}

/// The join of one program's nodes with its source map.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NodeJoin {
    nodes: Vec<NodeInfo>,
}

impl NodeJoin {
    /// Join `nodes` with `map`.
    pub fn new(_map: &SourceMap, _nodes: &[NodeInfo]) -> NodeJoin {
        unimplemented!("node join")
    }

    /// The nodes this join was built from.
    pub fn nodes(&self) -> &[NodeInfo] {
        &self.nodes
    }

    /// The segments of the node with this id.
    pub fn segments(&self, _id: &NodeId) -> Option<&NodeSegments> {
        unimplemented!("node join")
    }

    /// The node whose own code is segment `index`.
    pub fn node_for_segment(&self, _index: usize) -> Option<&NodeInfo> {
        unimplemented!("node join")
    }

    /// The node of segment `index` or of its closest enclosing segment that has one.
    pub fn enclosing_node(&self, _index: usize) -> Option<&NodeInfo> {
        unimplemented!("node join")
    }

    /// The node that the byte at `offset` of the generated code belongs to.
    pub fn node_for_generated(&self, _map: &SourceMap, _offset: usize) -> Option<&NodeInfo> {
        unimplemented!("node join")
    }
}
