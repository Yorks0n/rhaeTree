use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;

use super::{NodeId, Tree, TreeNode};

static NEXT_VIEWER_REVISION: AtomicU64 = AtomicU64::new(1);

fn next_revision() -> u64 {
    NEXT_VIEWER_REVISION.fetch_add(1, Ordering::Relaxed)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TextSearchType {
    Contains,
    StartsWith,
    EndsWith,
    Matches,
    Regex,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SelectionMode {
    Clade,
    Nodes,
    Tips,
    Taxa,
}

#[derive(Debug, Clone)]
pub struct TreeViewer {
    trees: Vec<Arc<Tree>>,
    original_trees: Vec<Arc<Tree>>,          // Store original trees for rerooting
    rooted_trees: Vec<Option<Arc<Tree>>>,    // Store rerooted versions
    unordered_trees: Vec<Option<Arc<Tree>>>, // Store trees before ordering
    current_tree_index: usize,
    tree_revision: u64,
    selection_revision: u64,
    selected_nodes: HashSet<NodeId>,
    selected_tips: HashSet<NodeId>,
    selected_branch: Option<NodeId>,
    selection_mode: SelectionMode,
    pub zoom: f32,
    pub vertical_expansion: f32,
}

#[derive(Clone)]
pub struct TreeSnapshot {
    index: usize,
    tree: Arc<Tree>,
}

impl TreeSnapshot {
    pub fn sync_annotations(&mut self, index: usize, tree: &Tree) {
        if self.index != index {
            return;
        }
        let target = Arc::make_mut(&mut self.tree);
        target.internal_label_mode = tree.internal_label_mode;
        for node in &mut target.nodes {
            if let Some(source) = tree.node(node.id) {
                node.label = source.label.clone();
                node.attributes = source.attributes.clone();
                node.numeric_attributes = source.numeric_attributes.clone();
            }
        }
    }
}

impl TreeViewer {
    pub fn new() -> Self {
        Self {
            trees: Vec::new(),
            original_trees: Vec::new(),
            rooted_trees: Vec::new(),
            unordered_trees: Vec::new(),
            current_tree_index: 0,
            tree_revision: next_revision(),
            selection_revision: next_revision(),
            selected_nodes: HashSet::new(),
            selected_tips: HashSet::new(),
            selected_branch: None,
            selection_mode: SelectionMode::Nodes,
            zoom: 1.0,
            vertical_expansion: 1.0,
        }
    }

    fn bump_tree_revision(&mut self) {
        self.tree_revision = next_revision();
    }

    fn bump_selection_revision(&mut self) {
        self.selection_revision = next_revision();
    }

    pub fn tree_revision(&self) -> u64 {
        self.tree_revision
    }

    pub fn selection_revision(&self) -> u64 {
        self.selection_revision
    }

    pub fn set_trees(&mut self, trees: Vec<Tree>) {
        let shared: Vec<Arc<Tree>> = trees.into_iter().map(Arc::new).collect();
        self.original_trees = shared.clone();
        self.rooted_trees = vec![None; shared.len()];
        self.unordered_trees = vec![None; shared.len()];
        self.trees = shared;
        self.current_tree_index = 0;
        self.bump_tree_revision();
        self.clear_selection();
    }

    pub fn trees(&self) -> &[Arc<Tree>] {
        &self.trees
    }

    pub fn current_tree(&self) -> Option<&Tree> {
        self.trees.get(self.current_tree_index).map(Arc::as_ref)
    }

    pub fn current_tree_arc(&self) -> Option<Arc<Tree>> {
        self.trees.get(self.current_tree_index).cloned()
    }

    pub fn current_tree_mut(&mut self) -> Option<&mut Tree> {
        if self.current_tree_index < self.trees.len() {
            self.bump_tree_revision();
            self.trees.get_mut(self.current_tree_index).map(Arc::make_mut)
        } else {
            None
        }
    }

    pub fn set_internal_label_mode(&mut self, mode: super::attributes::InternalLabelMode) {
        let index = self.current_tree_index;
        let same_as_original = self
            .trees
            .get(index)
            .zip(self.original_trees.get(index))
            .is_some_and(|(a, b)| Arc::ptr_eq(a, b));

        if let Some(tree) = self.trees.get_mut(index) {
            Arc::make_mut(tree).internal_label_mode = mode;
        }
        if same_as_original {
            if let Some(updated) = self.trees.get(index).cloned() {
                self.original_trees[index] = updated;
            }
        } else if let Some(tree) = self.original_trees.get_mut(index) {
            Arc::make_mut(tree).internal_label_mode = mode;
        }
        for trees in [&mut self.rooted_trees, &mut self.unordered_trees] {
            if let Some(Some(tree)) = trees.get_mut(index) {
                Arc::make_mut(tree).internal_label_mode = mode;
            }
        }
        self.bump_tree_revision();
    }

    pub fn set_node_attribute(&mut self, node_id: NodeId, key: &str, value: &str) {
        let index = self.current_tree_index;
        let same_as_original = self
            .trees
            .get(index)
            .zip(self.original_trees.get(index))
            .is_some_and(|(a, b)| Arc::ptr_eq(a, b));

        if let Some(tree) = self.trees.get_mut(index) {
            if let Some(node) = Arc::make_mut(tree).nodes.get_mut(node_id) {
                node.set_attribute(key.to_string(), value.to_string());
            }
        }
        if same_as_original {
            if let Some(updated) = self.trees.get(index).cloned() {
                self.original_trees[index] = updated;
            }
        } else if let Some(tree) = self.original_trees.get_mut(index) {
            if let Some(node) = Arc::make_mut(tree).nodes.get_mut(node_id) {
                node.set_attribute(key.to_string(), value.to_string());
            }
        }
        for trees in [&mut self.rooted_trees, &mut self.unordered_trees] {
            if let Some(Some(tree)) = trees.get_mut(index) {
                if let Some(node) = Arc::make_mut(tree).nodes.get_mut(node_id) {
                    node.set_attribute(key.to_string(), value.to_string());
                }
            }
        }
        self.bump_tree_revision();
    }

    pub fn current_tree_index(&self) -> usize {
        self.current_tree_index
    }

    pub fn tree_count(&self) -> usize {
        self.trees.len()
    }

    pub fn show_tree(&mut self, index: usize) {
        if index < self.trees.len() {
            if self.current_tree_index != index {
                self.current_tree_index = index;
                self.bump_tree_revision();
            }
            self.clear_selection();
        }
    }

    pub fn snapshot_current_tree(&self) -> Option<TreeSnapshot> {
        self.current_tree_arc().map(|tree| TreeSnapshot {
            index: self.current_tree_index,
            tree,
        })
    }

    pub fn restore_snapshot(&mut self, snapshot: TreeSnapshot) {
        if snapshot.index < self.trees.len() {
            self.trees[snapshot.index] = snapshot.tree;
            self.bump_tree_revision();
            self.show_tree(snapshot.index);
        }
    }

    pub fn show_next_tree(&mut self) {
        if self.current_tree_index + 1 < self.trees.len() {
            self.current_tree_index += 1;
            self.bump_tree_revision();
            self.clear_selection();
        }
    }

    pub fn show_previous_tree(&mut self) {
        if self.current_tree_index > 0 {
            self.current_tree_index -= 1;
            self.bump_tree_revision();
            self.clear_selection();
        }
    }

    pub fn selected_nodes(&self) -> &HashSet<NodeId> {
        &self.selected_nodes
    }

    pub fn selected_tips(&self) -> &HashSet<NodeId> {
        &self.selected_tips
    }

    pub fn selected_branch(&self) -> Option<NodeId> {
        self.selected_branch
    }

    pub fn clear_selection(&mut self) {
        if !self.selected_nodes.is_empty()
            || !self.selected_tips.is_empty()
            || self.selected_branch.is_some()
        {
            self.selected_nodes.clear();
            self.selected_tips.clear();
            self.selected_branch = None;
            self.bump_selection_revision();
        }
    }

    pub fn selection_mode(&self) -> SelectionMode {
        self.selection_mode
    }

    pub fn set_selection_mode(&mut self, mode: SelectionMode) {
        if self.selection_mode != mode {
            self.selection_mode = mode;
            self.bump_selection_revision();
        }
        // TODO: Convert selection between modes
    }

    pub fn select_branch_node(&mut self, node_id: NodeId) {
        self.clear_selection();
        self.selected_nodes.insert(node_id);
        self.selected_branch = Some(node_id);
        self.bump_selection_revision();
    }

    pub fn select_clade_nodes(&mut self, node_id: NodeId) {
        let nodes_to_select = self.current_tree().map(|tree| {
            let mut stack = vec![node_id];
            let mut nodes = Vec::new();
            while let Some(current) = stack.pop() {
                nodes.push(current);
                stack.extend(tree.nodes[current].children.iter().copied());
            }
            nodes
        });

        self.clear_selection();
        if let Some(nodes) = nodes_to_select {
            for id in nodes {
                self.selected_nodes.insert(id);
            }
            self.selected_branch = Some(node_id);
            self.bump_selection_revision();
        }
    }

    pub fn select_tip_label(&mut self, node_id: NodeId) {
        let ancestors = self.current_tree().map(|tree| {
            let mut lineage = Vec::new();
            let mut current = tree.nodes[node_id].parent;
            while let Some(parent) = current {
                lineage.push(parent);
                current = tree.nodes[parent].parent;
            }
            lineage
        });

        self.clear_selection();
        self.selected_tips.insert(node_id);
        if let Some(lineage) = ancestors {
            for id in lineage {
                self.selected_nodes.insert(id);
            }
        }
        self.bump_selection_revision();
    }

    pub fn select_clade_tips(&mut self, node_id: NodeId) {
        let (nodes, tips) = if let Some(tree) = self.current_tree() {
            let mut stack = vec![node_id];
            let mut nodes = Vec::new();
            let mut tips = Vec::new();
            while let Some(current) = stack.pop() {
                nodes.push(current);
                let node = &tree.nodes[current];
                if node.is_leaf() {
                    tips.push(current);
                } else {
                    stack.extend(node.children.iter().copied());
                }
            }
            if let Some(parent) = tree.nodes[node_id].parent {
                nodes.push(parent);
            }
            (nodes, tips)
        } else {
            (Vec::new(), Vec::new())
        };

        self.clear_selection();
        for id in nodes {
            self.selected_nodes.insert(id);
        }
        for id in tips {
            self.selected_tips.insert(id);
        }
        if self
            .current_tree()
            .is_some_and(|tree| tree.nodes.get(node_id).is_some())
        {
            self.selected_branch = Some(node_id);
        }
        self.bump_selection_revision();
    }

    pub fn select_taxa(
        &mut self,
        attribute_name: Option<&str>,
        search_type: TextSearchType,
        search_string: &str,
        case_sensitive: bool,
    ) {
        if let Some(tree) = self.current_tree() {
            let external_node_ids: Vec<NodeId> =
                tree.external_nodes().iter().map(|n| n.id).collect();
            let mut selected_ids = Vec::new();

            for node_id in external_node_ids {
                if let Some(node) = tree.node(node_id) {
                    if Self::matches_taxon(
                        node,
                        attribute_name,
                        search_type,
                        search_string,
                        case_sensitive,
                    ) {
                        selected_ids.push(node_id);
                    }
                }
            }

            self.clear_selection();
            if !selected_ids.is_empty() {
                for node_id in selected_ids {
                    self.selected_tips.insert(node_id);
                }
                self.bump_selection_revision();
            }
        }
    }

    pub fn zoom(&self) -> f32 {
        self.zoom
    }

    pub fn set_zoom(&mut self, zoom: f32) {
        self.zoom = zoom.max(1.0).min(10.0);
    }

    pub fn vertical_expansion(&self) -> f32 {
        self.vertical_expansion
    }

    pub fn set_vertical_expansion(&mut self, expansion: f32) {
        self.vertical_expansion = expansion.max(1.0).min(5.0);
    }

    pub fn reroot_at_branch(&mut self, node_id: NodeId) {
        // Get original tree for this index
        if let Some(original_tree) = self.original_trees.get(self.current_tree_index) {
            if node_id >= original_tree.nodes.len() {
                return;
            }

            // Get the parent of the selected node to identify the branch
            let parent_id = original_tree.nodes[node_id].parent;
            if parent_id.is_none() {
                // Cannot reroot at root branch
                return;
            }

            // Create a new tree with virtual root inserted
            let rooted_tree = Self::create_rooted_tree_with_virtual_root(
                original_tree,
                node_id,
                parent_id.unwrap(),
            );

            if let Some(rooted) = rooted_tree {
                let shared = Arc::new(rooted);
                // Store the rooted tree
                self.rooted_trees[self.current_tree_index] = Some(Arc::clone(&shared));
                self.trees[self.current_tree_index] = shared;
                // Clear unordered tree state since tree structure changed
                self.unordered_trees[self.current_tree_index] = None;
                self.bump_tree_revision();
                self.clear_selection();
            }
        }
    }

    pub fn reroot_at_node(&mut self, node_id: NodeId) {
        // Backward compatibility - reroot at the branch leading to this node
        self.reroot_at_branch(node_id);
    }

    pub fn midpoint_root(&mut self) {
        let mut changed = false;
        if let Some(tree_arc) = self.trees.get_mut(self.current_tree_index) {
            let adjacency = Self::build_adjacency(tree_arc);
            if adjacency.is_empty() {
                return;
            }

            let edge_lengths = Self::collect_edge_lengths(tree_arc);
            let start = tree_arc
                .nodes
                .iter()
                .find(|node| node.is_leaf())
                .map(|node| node.id)
                .unwrap_or(0);

            let (first_leaf, _, _) = Self::farthest_leaf(&adjacency, start);
            let (_second_leaf, diameter, path) = Self::farthest_leaf(&adjacency, first_leaf);

            if path.is_empty() || diameter <= f64::EPSILON {
                return;
            }

            let midpoint_distance = diameter / 2.0;
            let mut traversed = 0.0;
            let mut new_root = path[0];

            for window in path.windows(2) {
                let a = window[0];
                let b = window[1];
                let length = edge_lengths.get(&(a, b)).copied().unwrap_or(1.0);

                if traversed + length >= midpoint_distance {
                    let offset = midpoint_distance - traversed;
                    new_root = if offset <= length / 2.0 { a } else { b };
                    break;
                } else {
                    traversed += length;
                    new_root = b;
                }
            }

            if tree_arc.nodes.get(new_root).is_some() {
                let tree = Arc::make_mut(tree_arc);
                Self::reroot_tree(tree, new_root, &adjacency, &edge_lengths);
                changed = true;
            }
        }
        if changed {
            // Clear unordered tree state since tree structure changed
            self.unordered_trees[self.current_tree_index] = None;
            self.bump_tree_revision();
            self.clear_selection();
        }
    }

    fn build_adjacency(tree: &Tree) -> Vec<Vec<(NodeId, f64)>> {
        if tree.nodes.is_empty() {
            return Vec::new();
        }

        let mut adjacency = vec![Vec::new(); tree.nodes.len()];
        for node in &tree.nodes {
            if let Some(parent) = node.parent {
                let length = node.length.unwrap_or(1.0);
                adjacency[node.id].push((parent, length));
                adjacency[parent].push((node.id, length));
            }
        }

        adjacency
    }

    fn collect_edge_lengths(tree: &Tree) -> HashMap<(NodeId, NodeId), f64> {
        let mut lengths = HashMap::new();
        for node in &tree.nodes {
            if let Some(parent) = node.parent {
                let value = node.length.unwrap_or(1.0);
                lengths.insert((node.id, parent), value);
                lengths.insert((parent, node.id), value);
            }
        }
        lengths
    }

    fn farthest_leaf(
        adjacency: &[Vec<(NodeId, f64)>],
        start: NodeId,
    ) -> (NodeId, f64, Vec<NodeId>) {
        if adjacency.is_empty() {
            return (start, 0.0, vec![start]);
        }

        let mut parents: Vec<Option<NodeId>> = vec![None; adjacency.len()];
        let mut best_node = start;
        let mut best_distance = -1.0;

        fn dfs(
            node: NodeId,
            parent: Option<NodeId>,
            distance: f64,
            adjacency: &[Vec<(NodeId, f64)>],
            parents: &mut [Option<NodeId>],
            best_node: &mut NodeId,
            best_distance: &mut f64,
        ) {
            parents[node] = parent;
            let mut has_child = false;
            for &(next, weight) in &adjacency[node] {
                if Some(next) == parent {
                    continue;
                }
                has_child = true;
                dfs(
                    next,
                    Some(node),
                    distance + weight,
                    adjacency,
                    parents,
                    best_node,
                    best_distance,
                );
            }

            let is_leaf = !has_child;
            if (is_leaf && parent.is_some()) || adjacency[node].is_empty() {
                if distance > *best_distance {
                    *best_distance = distance;
                    *best_node = node;
                }
            }
        }

        dfs(
            start,
            None,
            0.0,
            adjacency,
            &mut parents,
            &mut best_node,
            &mut best_distance,
        );

        if best_distance < 0.0 {
            return (start, 0.0, vec![start]);
        }

        let mut path = Vec::new();
        let mut current = best_node;
        path.push(current);
        while let Some(parent) = parents[current] {
            current = parent;
            path.push(current);
        }
        path.reverse();

        (best_node, best_distance, path)
    }

    fn create_rooted_tree_with_virtual_root(
        original_tree: &Tree,
        child_node_id: NodeId,
        parent_node_id: NodeId,
    ) -> Option<Tree> {
        // Clone the original tree to work with
        let mut new_tree = original_tree.clone();

        // Get the branch length between child and parent
        let branch_length = new_tree.nodes[child_node_id].length.unwrap_or(0.0);

        // Create an anonymous virtual root node. The root is structural only and
        // should not appear as a user-visible label when rendering or saving.
        let virtual_root_id = new_tree.nodes.len();
        let virtual_root = TreeNode::new(virtual_root_id, None, None);

        // Add the virtual root to nodes first
        new_tree.nodes.push(virtual_root);

        // Build adjacency list that includes the virtual root
        let mut adjacency = vec![Vec::new(); new_tree.nodes.len()];
        let mut edge_lengths = HashMap::new();

        // Build adjacency for original tree
        for node in &original_tree.nodes {
            if let Some(parent) = node.parent {
                let length = node.length.unwrap_or(1.0);
                // Skip the edge between child and parent that we're splitting
                if (node.id == child_node_id && parent == parent_node_id)
                    || (node.id == parent_node_id && parent == child_node_id)
                {
                    continue;
                }
                adjacency[node.id].push((parent, length));
                adjacency[parent].push((node.id, length));
                edge_lengths.insert((node.id, parent), length);
                edge_lengths.insert((parent, node.id), length);
            }
        }

        // Add edges from virtual root to the two subtrees
        let half_length = branch_length / 2.0;
        adjacency[virtual_root_id].push((child_node_id, half_length));
        adjacency[child_node_id].push((virtual_root_id, half_length));
        adjacency[virtual_root_id].push((parent_node_id, half_length));
        adjacency[parent_node_id].push((virtual_root_id, half_length));

        edge_lengths.insert((virtual_root_id, child_node_id), half_length);
        edge_lengths.insert((child_node_id, virtual_root_id), half_length);
        edge_lengths.insert((virtual_root_id, parent_node_id), half_length);
        edge_lengths.insert((parent_node_id, virtual_root_id), half_length);

        // Now reorient the entire tree from the virtual root
        let mut visited = vec![false; new_tree.nodes.len()];
        Self::orient_tree(
            &mut new_tree,
            virtual_root_id,
            None,
            &adjacency,
            &edge_lengths,
            &mut visited,
        );

        // Set the virtual root as the new root
        new_tree.root = Some(virtual_root_id);

        Some(new_tree)
    }

    fn reroot_tree(
        tree: &mut Tree,
        new_root: NodeId,
        adjacency: &[Vec<(NodeId, f64)>],
        edge_lengths: &HashMap<(NodeId, NodeId), f64>,
    ) {
        if adjacency.is_empty() {
            tree.root = Some(new_root);
            return;
        }

        let mut visited = vec![false; tree.nodes.len()];
        Self::orient_tree(tree, new_root, None, adjacency, edge_lengths, &mut visited);
        tree.root = Some(new_root);
    }

    fn orient_tree(
        tree: &mut Tree,
        node: NodeId,
        parent: Option<NodeId>,
        adjacency: &[Vec<(NodeId, f64)>],
        edge_lengths: &HashMap<(NodeId, NodeId), f64>,
        visited: &mut [bool],
    ) {
        if visited[node] {
            return;
        }
        visited[node] = true;

        let neighbors: Vec<NodeId> = adjacency[node]
            .iter()
            .filter_map(|(next, _)| {
                if Some(*next) == parent {
                    None
                } else {
                    Some(*next)
                }
            })
            .collect();

        if let Some(entry) = tree.nodes.get_mut(node) {
            entry.parent = parent;
            entry.length = parent.and_then(|p| edge_lengths.get(&(node, p)).copied());
            if parent.is_none() {
                entry.length = None;
            }
            entry.children.clear();
            entry.children.extend(neighbors.iter().copied());
        }

        for next in neighbors {
            Self::orient_tree(tree, next, Some(node), adjacency, edge_lengths, visited);
        }
    }

    fn matches_taxon(
        node: &TreeNode,
        attribute_name: Option<&str>,
        search_type: TextSearchType,
        search_string: &str,
        case_sensitive: bool,
    ) -> bool {
        let query = if case_sensitive {
            search_string.to_string()
        } else {
            search_string.to_lowercase()
        };

        if let Some(attr_name) = attribute_name {
            if attr_name == "!name" {
                // Search both name (original) and label fields
                if let Some(name) = &node.name {
                    if Self::matches_text(name, &query, search_type, case_sensitive) {
                        return true;
                    }
                }
                if let Some(label) = &node.label {
                    if Self::matches_text(label, &query, search_type, case_sensitive) {
                        return true;
                    }
                }
                return false;
            } else if let Some(value) = node.get_attribute(attr_name) {
                return Self::matches_text(value, &query, search_type, case_sensitive);
            }
        } else {
            // Search all attributes, including both name and label
            if let Some(name) = &node.name {
                if Self::matches_text(name, &query, search_type, case_sensitive) {
                    return true;
                }
            }
            if let Some(label) = &node.label {
                if Self::matches_text(label, &query, search_type, case_sensitive) {
                    return true;
                }
            }
            for value in node.attributes.values() {
                if Self::matches_text(value, &query, search_type, case_sensitive) {
                    return true;
                }
            }
        }

        false
    }

    fn matches_text(
        text: &str,
        query: &str,
        search_type: TextSearchType,
        case_sensitive: bool,
    ) -> bool {
        let target = if case_sensitive {
            text.to_string()
        } else {
            text.to_lowercase()
        };

        match search_type {
            TextSearchType::Contains => target.contains(query),
            TextSearchType::StartsWith => target.starts_with(query),
            TextSearchType::EndsWith => target.ends_with(query),
            TextSearchType::Matches => target == query,
            TextSearchType::Regex => {
                // TODO: Implement regex matching
                false
            }
        }
    }

    /// Apply node ordering to the current tree
    /// If `increasing` is true, smaller clades come first; otherwise larger clades come first
    pub fn apply_node_ordering(&mut self, increasing: bool) {
        // Save current tree before ordering if not already saved (O(1) Arc clone)
        if self
            .unordered_trees
            .get(self.current_tree_index)
            .map_or(true, |t| t.is_none())
        {
            if let Some(tree) = self.trees.get(self.current_tree_index).cloned() {
                if self.current_tree_index < self.unordered_trees.len() {
                    self.unordered_trees[self.current_tree_index] = Some(tree);
                }
            }
        }

        // Apply ordering
        if let Some(tree) = self.trees.get_mut(self.current_tree_index) {
            Arc::make_mut(tree).order_nodes(increasing);
            self.bump_tree_revision();
        }
    }

    /// Restore tree to unordered state
    pub fn restore_unordered_tree(&mut self) {
        if let Some(unordered) = self
            .unordered_trees
            .get_mut(self.current_tree_index)
            .and_then(Option::take)
        {
            self.trees[self.current_tree_index] = unordered;
            self.bump_tree_revision();
        }
    }
}
