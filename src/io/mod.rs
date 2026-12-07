use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::fs;
use std::path::Path;

use anyhow::{anyhow, bail, Context, Result};
use phylotree::tree::{NewickFormat, Tree as PhyloTree};

use crate::tree::{
    NodeId, Tree, TreeBundle, TreeFileFormat, TreeNode, SERIALIZED_NODE_ID_ATTRIBUTE,
};

pub fn load_trees(path: &Path) -> Result<TreeBundle> {
    let raw = fs::read_to_string(path)
        .with_context(|| format!("failed to read tree file: {}", path.display()))?;

    let format = detect_format(path, &raw);
    let (mut trees, metadata) = match format {
        TreeFileFormat::Newick => (parse_newick(&raw)?, BTreeMap::new()),
        TreeFileFormat::Nexus => (parse_nexus(&raw)?, BTreeMap::new()),
        TreeFileFormat::Rtr => parse_rtr(&raw)?,
    };

    if trees.is_empty() {
        bail!("tree file did not contain any trees");
    }
    for (index, tree) in trees.iter_mut().enumerate() {
        if let Some(mode) = metadata
            .get(&format!("tree.{index}.internalLabels"))
            .and_then(|v| crate::tree::attributes::InternalLabelMode::parse(v))
        {
            tree.internal_label_mode = mode;
        }
    }

    let mut bundle = TreeBundle::new(format, trees);
    bundle.metadata = metadata;
    Ok(bundle)
}

fn detect_format(path: &Path, raw: &str) -> TreeFileFormat {
    if path
        .extension()
        .and_then(|ext| ext.to_str())
        .map(|ext| ext.eq_ignore_ascii_case("rtr"))
        .unwrap_or(false)
    {
        return TreeFileFormat::Rtr;
    }

    // Check first non-empty, non-comment line
    for line in raw.lines() {
        let trimmed = line.trim();

        // Skip empty lines
        if trimmed.is_empty() {
            continue;
        }

        // Skip pure comment lines
        if trimmed.starts_with('[') && trimmed.ends_with(']') {
            continue;
        }

        // Check for NEXUS format indicator
        if trimmed.to_ascii_uppercase().starts_with("#NEXUS") {
            return TreeFileFormat::Nexus;
        }

        // If first significant line doesn't start with #NEXUS, it's likely Newick
        // Common Newick patterns: starts with '(' or a taxon name
        if trimmed.starts_with('(') || trimmed.contains("(") && trimmed.contains(")") {
            return TreeFileFormat::Newick;
        }

        // Additional Nexus indicators
        let upper = trimmed.to_ascii_uppercase();
        if upper.starts_with("BEGIN RHAETREE") {
            return TreeFileFormat::Rtr;
        }
        if upper.starts_with("BEGIN ") || upper.starts_with("TREE ") {
            return TreeFileFormat::Nexus;
        }
    }

    // Default to Newick if uncertain
    TreeFileFormat::Newick
}

fn parse_newick(raw: &str) -> Result<Vec<Tree>> {
    let mut trees = Vec::new();
    let mut remaining = raw.trim();
    while !remaining.is_empty() {
        while remaining.starts_with('[') {
            let end = matching_bracket_end(remaining)
                .ok_or_else(|| anyhow!("unclosed Newick comment"))?;
            remaining = remaining[end..].trim_start();
        }
        if remaining.is_empty() {
            break;
        }
        let Some(end) = first_statement_semicolon(remaining) else {
            bail!("unterminated Newick tree #{}", trees.len() + 1);
        };
        let candidate = remaining[..=end].trim();
        remaining = remaining[end + 1..].trim();
        if candidate.is_empty() {
            continue;
        }
        if !candidate.ends_with(';') {
            continue;
        }

        let newick = normalise_newick(candidate);
        let index = trees.len();
        let tree = build_tree(index, None, newick)?;
        trees.push(tree);
    }

    Ok(trees)
}

fn parse_nexus(raw: &str) -> Result<Vec<Tree>> {
    let mut trees = Vec::new();
    let mut block = String::new();
    let mut translate_map = BTreeMap::new();
    let mut taxa_attributes: BTreeMap<String, Vec<(String, String)>> = BTreeMap::new();
    let mut remaining = raw.trim().trim_start_matches('\u{feff}');
    if remaining
        .get(..6)
        .is_some_and(|s| s.eq_ignore_ascii_case("#NEXUS"))
    {
        remaining = remaining[6..].trim_start();
    }
    while !remaining.trim().is_empty() {
        remaining = remaining.trim_start();
        while remaining.starts_with('[') {
            let end =
                matching_bracket_end(remaining).ok_or_else(|| anyhow!("unclosed NEXUS comment"))?;
            remaining = remaining[end..].trim_start();
        }
        if remaining.is_empty() {
            break;
        }
        let end = first_statement_semicolon(remaining)
            .ok_or_else(|| anyhow!("unterminated NEXUS statement"))?;
        let statement = remaining[..end].trim();
        remaining = &remaining[end + 1..];
        let mut words = statement.splitn(2, char::is_whitespace);
        let command = words.next().unwrap_or_default().to_ascii_lowercase();
        let body = words.next().unwrap_or_default().trim();
        match command.as_str() {
            "begin" => {
                block = body.to_ascii_lowercase();
                if block == "trees" {
                    translate_map.clear();
                }
            }
            "end" | "endblock" => block.clear(),
            "translate" if block == "trees" => {
                parse_nexus_translate_statement(statement, &mut translate_map);
            }
            "taxlabels" if block == "taxa" => {
                let mut rest = body;
                let mut current: Option<String> = None;
                while !rest.trim().is_empty() {
                    rest = rest.trim_start();
                    if rest.starts_with('[') {
                        let end = matching_bracket_end(rest)
                            .ok_or_else(|| anyhow!("unclosed TAXLABELS annotation"))?;
                        if let Some(name) = current.as_ref() {
                            taxa_attributes
                                .entry(name.clone())
                                .or_default()
                                .extend(crate::tree::parse_comment_attributes(&rest[1..end - 1]));
                        }
                        rest = &rest[end..];
                    } else {
                        let end = nexus_name_end(rest)?;
                        if end == 0 {
                            bail!("invalid TAXLABELS name near {rest}");
                        }
                        current = Some(normalize_nexus_token(&rest[..end]));
                        rest = &rest[end..];
                    }
                }
            }
            "tree" | "utree" if block == "trees" => {
                let (label, newick) = parse_nexus_tree_line(statement)?;
                let mut tree = build_tree(trees.len(), label, newick)
                    .with_context(|| format!("NEXUS tree #{}", trees.len() + 1))?;
                apply_translate_map_to_tree(&mut tree, &translate_map);
                trees.push(tree);
            }
            _ => {}
        }
    }
    for tree in &mut trees {
        for node in tree.nodes.iter_mut().filter(|node| node.is_leaf()) {
            if let Some(fields) = node
                .name
                .as_ref()
                .and_then(|name| taxa_attributes.get(name))
            {
                for (key, value) in fields {
                    // Node-local annotations take precedence over taxon defaults.
                    if !node.attributes.contains_key(key) {
                        node.set_attribute(key.clone(), value.clone());
                    }
                }
            }
        }
    }
    Ok(trees)
}

fn nexus_name_end(value: &str) -> Result<usize> {
    let quote = value.chars().next().filter(|c| matches!(c, '\'' | '"'));
    if let Some(quote) = quote {
        let mut chars = value.char_indices().peekable();
        chars.next();
        while let Some((i, ch)) = chars.next() {
            if quote == '"' && ch == '\\' {
                chars.next();
                continue;
            }
            if ch == quote {
                if chars.peek().is_some_and(|(_, next)| *next == quote) {
                    chars.next();
                } else {
                    return Ok(i + ch.len_utf8());
                }
            }
        }
        bail!("unclosed quoted NEXUS name");
    }
    Ok(value
        .char_indices()
        .find(|(_, c)| c.is_whitespace() || matches!(*c, '[' | '='))
        .map(|(i, _)| i)
        .unwrap_or(value.len()))
}

fn parse_rtr(raw: &str) -> Result<(Vec<Tree>, BTreeMap<String, String>)> {
    let trees = parse_nexus(raw)?;
    let metadata = parse_rtr_settings_block(raw);
    Ok((trees, metadata))
}

fn parse_rtr_settings_block(raw: &str) -> BTreeMap<String, String> {
    let mut settings = BTreeMap::new();
    let mut in_block = false;

    for line in raw.lines() {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            continue;
        }

        let upper = trimmed.to_ascii_uppercase();
        if upper.starts_with("BEGIN RHAETREE") {
            in_block = true;
            continue;
        }
        if in_block && (upper.starts_with("END") || upper.starts_with("ENDBLOCK")) {
            break;
        }
        if !in_block {
            continue;
        }

        if !trimmed.to_ascii_lowercase().starts_with("set ") {
            continue;
        }

        let body = trimmed[4..].trim().trim_end_matches(';').trim();
        let mut parts = body.splitn(2, '=');
        let Some(key) = parts.next().map(str::trim) else {
            continue;
        };
        let Some(value) = parts.next().map(str::trim) else {
            continue;
        };
        let value = value.trim_matches('"').trim_matches('\'').to_string();
        if !key.is_empty() {
            settings.insert(key.to_string(), value);
        }
    }

    settings
}

pub fn save_rtr<T: std::borrow::Borrow<Tree>>(
    path: &Path,
    trees: &[T],
    settings: &BTreeMap<String, String>,
) -> Result<()> {
    if trees.is_empty() {
        bail!("no trees to export");
    }

    let mut out = String::new();
    out.push_str("#NEXUS\n");

    let taxa = taxa_labels_from_tree(trees[0].borrow());
    out.push_str("begin taxa;\n");
    out.push_str(&format!("\tdimensions ntax={};\n", taxa.len()));
    out.push_str("\ttaxlabels\n");
    for label in taxa {
        out.push_str("\t");
        out.push_str(&quote_taxon_label(&label));
        out.push('\n');
    }
    out.push_str("\t;\n");
    out.push_str("end;\n\n");

    out.push_str("begin trees;\n");
    for (i, tree_ref) in trees.iter().enumerate() {
        let tree = tree_ref.borrow();
        let tree_name = tree
            .label
            .clone()
            .unwrap_or_else(|| format!("tree_{}", i + 1));
        let newick = serialize_tree_newick(tree)?;
        out.push_str(&format!(
            "\ttree {} = [&R] {}\n",
            quote_taxon_label(&tree_name),
            newick
        ));
    }
    out.push_str("end;\n\n");

    out.push_str("begin rhaetree;\n");
    out.push_str("\tset rtr.version=\"1\";\n");
    for (index, tree_ref) in trees.iter().enumerate() {
        let tree = tree_ref.borrow();
        out.push_str(&format!(
            "\tset tree.{index}.internalLabels=\"{}\";\n",
            tree.internal_label_mode.key()
        ));
    }
    for (key, value) in settings {
        out.push_str(&format!("\tset {}={};\n", key, format_setting_value(value)));
    }
    out.push_str("end;\n");

    fs::write(path, out).with_context(|| format!("failed to write RTR file: {}", path.display()))
}

fn serialize_tree_newick(tree: &Tree) -> Result<String> {
    let root = tree
        .root
        .ok_or_else(|| anyhow!("tree #{} has no root", tree.id + 1))?;
    if root >= tree.nodes.len() {
        bail!("tree #{} has an invalid root node", tree.id + 1);
    }

    let mut state = VisitTracker::Dense(vec![0u8; tree.nodes.len()]);
    let mut out = String::with_capacity(tree.newick.len().max(tree.nodes.len() * 8));
    append_newick_subtree(tree, root, &mut state, &mut out, true)?;
    if let VisitTracker::Dense(ref visits) = state {
        if visits.iter().any(|visit| *visit != 2) {
            bail!(
                "tree #{} contains nodes unreachable from its root",
                tree.id + 1
            );
        }
    }
    out.push(';');
    Ok(out)
}

pub(crate) fn serialize_subtree_nexus(tree: &Tree, root: NodeId) -> Result<String> {
    let Some(node) = tree.nodes.get(root) else {
        bail!(
            "tree #{} has an invalid subtree root node {root}",
            tree.id + 1
        );
    };

    let mut state = VisitTracker::Sparse(std::collections::HashMap::new());
    let mut out = String::with_capacity(128);
    out.push_str("#NEXUS\n\nBEGIN TREES;\n\tTREE subtree = [&R] ");
    // Keep a selected tip's branch length on an edge in a parenthesized tree.
    let single_tip = node.is_leaf();
    if single_tip {
        out.push('(');
    }
    append_newick_subtree(tree, root, &mut state, &mut out, false)?;
    if single_tip {
        out.push(')');
    }
    out.push_str(";\nEND;\n");
    Ok(out)
}

enum VisitTracker {
    Dense(Vec<u8>),
    Sparse(std::collections::HashMap<NodeId, u8>),
}

impl VisitTracker {
    fn get(&self, id: NodeId) -> u8 {
        match self {
            Self::Dense(v) => v[id],
            Self::Sparse(m) => m.get(&id).copied().unwrap_or(0),
        }
    }

    fn set(&mut self, id: NodeId, val: u8) {
        match self {
            Self::Dense(v) => v[id] = val,
            Self::Sparse(m) => {
                m.insert(id, val);
            }
        }
    }
}

fn append_newick_subtree(
    tree: &Tree,
    root_id: NodeId,
    state: &mut VisitTracker,
    out: &mut String,
    include_serialized_node_ids: bool,
) -> Result<()> {
    // Explicit stack avoids stack overflows on deep comb/caterpillar trees.
    enum Frame {
        Enter(NodeId),
        Comma,
        Exit(NodeId, bool),
    }

    let mut stack = vec![Frame::Enter(root_id)];
    while let Some(frame) = stack.pop() {
        match frame {
            Frame::Comma => out.push(','),
            Frame::Enter(node_id) => {
                let Some(node) = tree.nodes.get(node_id) else {
                    bail!("tree #{} references missing node {node_id}", tree.id + 1);
                };
                match state.get(node_id) {
                    1 => bail!("tree #{} contains a cycle at node {node_id}", tree.id + 1),
                    2 => bail!(
                        "tree #{} references node {node_id} more than once",
                        tree.id + 1
                    ),
                    _ => {}
                }
                state.set(node_id, 1);

                let has_children = !node.children.is_empty();
                stack.push(Frame::Exit(node_id, has_children));
                if has_children {
                    out.push('(');
                    for (index, &child_id) in node.children.iter().enumerate().rev() {
                        stack.push(Frame::Enter(child_id));
                        if index > 0 {
                            stack.push(Frame::Comma);
                        }
                    }
                }
            }
            Frame::Exit(node_id, has_children) => {
                if has_children {
                    out.push(')');
                }
                let node = &tree.nodes[node_id];
                if let Some(name) = node.name.as_deref() {
                    if node.name_quoted {
                        out.push('"');
                        out.push_str(&name.replace('"', "\"\""));
                        out.push('"');
                    } else {
                        out.push_str(&quote_newick_name(name));
                    }
                }
                append_node_annotations(node, out, include_serialized_node_ids);
                if node.parent.is_some() {
                    if let Some(length) = node.length {
                        if !length.is_finite() {
                            bail!(
                                "tree #{} node {node_id} has a non-finite branch length",
                                tree.id + 1
                            );
                        }
                        write!(out, ":{length}").expect("writing to String cannot fail");
                    }
                }
                state.set(node_id, 2);
            }
        }
    }
    Ok(())
}

fn quote_newick_name(name: &str) -> String {
    let needs_quote = name.is_empty()
        || name.chars().any(|c| {
            c.is_whitespace()
                || matches!(
                    c,
                    '(' | ')' | '[' | ']' | '{' | '}' | ':' | ';' | ',' | '"' | '\''
                )
        });
    if needs_quote {
        format!("\"{}\"", name.replace('"', "\"\""))
    } else {
        name.to_string()
    }
}

fn append_node_annotations(node: &TreeNode, out: &mut String, include_serialized_node_id: bool) {
    let mut annotations = Vec::with_capacity(node.attributes.len() + 2);
    if include_serialized_node_id {
        annotations.push(format!("{SERIALIZED_NODE_ID_ATTRIBUTE}={}", node.id));
    }
    if let Some(label) = node.label.as_deref() {
        annotations.push(format!("label={}", format_annotation_value(label)));
    }

    let mut attributes: Vec<_> = node
        .attributes
        .iter()
        .filter(|(key, _)| {
            !key.eq_ignore_ascii_case("label") && key.as_str() != SERIALIZED_NODE_ID_ATTRIBUTE
        })
        .collect();
    attributes.sort_by(|(left, _), (right, _)| left.cmp(right));
    for (key, value) in attributes {
        annotations.push(format!("{key}={}", format_annotation_value(value)));
    }

    if !annotations.is_empty() {
        out.push_str("[&");
        out.push_str(&annotations.join(","));
        out.push(']');
    }
}

fn format_annotation_value(value: &str) -> String {
    let trimmed = value.trim();
    let structured = [('{', '}'), ('(', ')')]
        .iter()
        .any(|(open, close)| trimmed.starts_with(*open) && trimmed.ends_with(*close));
    if value == trimmed
        && (structured
            || trimmed.parse::<f64>().is_ok()
            || matches!(
                trimmed.to_ascii_lowercase().as_str(),
                "true" | "false" | "null"
            ))
    {
        trimmed.to_string()
    } else {
        let mut encoded = String::with_capacity(value.len() + 2);
        encoded.push('"');
        for ch in value.chars() {
            match ch {
                '\\' => encoded.push_str("\\\\"),
                '"' => encoded.push_str("\\\""),
                ']' => encoded.push_str("\\u005D"),
                '\n' => encoded.push_str("\\n"),
                '\r' => encoded.push_str("\\r"),
                '\t' => encoded.push_str("\\t"),
                _ => encoded.push(ch),
            }
        }
        encoded.push('"');
        encoded
    }
}

fn taxa_labels_from_tree(tree: &Tree) -> Vec<String> {
    tree.nodes
        .iter()
        .filter(|n| n.is_leaf())
        .map(|n| {
            n.name
                .clone()
                .or_else(|| n.label.clone())
                .unwrap_or_else(|| format!("tip_{}", n.id))
        })
        .collect()
}

fn quote_taxon_label(label: &str) -> String {
    if label.is_empty() {
        return "''".to_string();
    }
    let needs_quote = label.chars().any(|c| {
        c.is_whitespace()
            || matches!(
                c,
                '(' | ')' | '[' | ']' | '{' | '}' | ':' | ';' | ',' | '\'' | '"' | '='
            )
    });
    if needs_quote {
        format!("'{}'", label.replace('\'', "''"))
    } else {
        label.to_string()
    }
}

fn format_setting_value(value: &str) -> String {
    if value.eq_ignore_ascii_case("true")
        || value.eq_ignore_ascii_case("false")
        || value.eq_ignore_ascii_case("null")
        || value.parse::<f64>().is_ok()
        || value.starts_with('#')
    {
        value.to_string()
    } else {
        format!("\"{}\"", value.replace('"', "\\\""))
    }
}

fn build_tree(index: usize, label: Option<String>, newick: String) -> Result<Tree> {
    match parse_phylo_with_fallback(&newick) {
        Ok((phylo, canonical_newick)) => Ok(Tree::new(index, label, canonical_newick, phylo)),
        Err(err) => Err(anyhow!("failed to parse newick tree: {err}")),
    }
}

fn parse_phylo_with_fallback(newick: &str) -> Result<(PhyloTree, String)> {
    let sanitized = sanitize_nested_label_annotations(newick);
    let mut prefix = "__rhaetree_quoted_".to_string();
    while sanitized.contains(&prefix) {
        prefix.push('_');
    }
    let mut names = BTreeMap::new();
    let mut prepared = String::new();
    let mut remaining = sanitized.as_str();
    while let Some(ch) = remaining.chars().next() {
        if ch == '[' {
            let end = matching_bracket_end(remaining)
                .ok_or_else(|| anyhow!("unclosed Newick annotation"))?;
            let fields = crate::tree::parse_comment_attributes(&remaining[1..end - 1]);
            if !fields.is_empty() {
                prepared.push_str("[&");
                prepared.push_str(
                    &fields
                        .into_iter()
                        .map(|(key, value)| format!("{key}={}", format_annotation_value(&value)))
                        .collect::<Vec<_>>()
                        .join(","),
                );
                prepared.push(']');
            }
            remaining = &remaining[end..];
        } else if matches!(ch, '\'' | '"') {
            let quote = ch;
            let mut chars = remaining.char_indices().peekable();
            chars.next();
            let mut value = String::new();
            let mut end = None;
            while let Some((i, c)) = chars.next() {
                if c == quote {
                    if chars.peek().is_some_and(|(_, next)| *next == quote) {
                        chars.next();
                        value.push(c);
                    } else {
                        end = Some(i + c.len_utf8());
                        break;
                    }
                } else {
                    value.push(c);
                }
            }
            let end = end.ok_or_else(|| anyhow!("unclosed quoted Newick name"))?;
            let token = format!("{prefix}{}", names.len());
            names.insert(token.clone(), value);
            prepared.push_str(&token);
            remaining = &remaining[end..];
        } else {
            prepared.push(ch);
            remaining = &remaining[ch.len_utf8()..];
        }
    }
    if !prepared.trim_start().starts_with('(') {
        bail!("expected a parenthesized Newick tree");
    }
    let mut phylo = PhyloTree::from_newick(&prepared).map_err(|err| anyhow!("{err}"))?;
    for id in 0..phylo.size() {
        let node = phylo.get_mut(&id)?;
        if let Some(value) = node.name.as_ref().and_then(|name| names.get(name)) {
            node.name = Some(format!("\"{}\"", value.replace('"', "\"\"")));
        }
    }
    let canonical_newick = phylo
        .to_formatted_newick(NewickFormat::NoComments)
        .unwrap_or_else(|_| newick.to_string());
    Ok((phylo, canonical_newick))
}

fn sanitize_nested_label_annotations(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut i = 0usize;
    while i < s.len() {
        let rem = &s[i..];
        if rem.starts_with('[') {
            if let Some(end_rel) = matching_bracket_end(rem) {
                let comment = &rem[..end_rel];
                if let Some(value) = extract_nested_label_value(comment) {
                    out.push_str("[&label=");
                    out.push_str(value);
                    out.push(']');
                } else {
                    out.push_str(comment);
                }
                i += end_rel;
                continue;
            }
        }
        let ch = rem.chars().next().unwrap_or('\0');
        out.push(ch);
        i += ch.len_utf8();
    }
    out
}

fn extract_nested_label_value(comment: &str) -> Option<&str> {
    let prefix = "[&label=\"[&label=";
    let suffix = "]\"]";
    if comment.starts_with(prefix) && comment.ends_with(suffix) {
        let start = prefix.len();
        let end = comment.len().saturating_sub(suffix.len());
        if start < end {
            return Some(&comment[start..end]);
        }
    }
    None
}

fn parse_nexus_tree_line(line: &str) -> Result<(Option<String>, String)> {
    let (command, tree_def) = line
        .split_once(char::is_whitespace)
        .ok_or_else(|| anyhow!("missing NEXUS tree definition"))?;
    if !command.eq_ignore_ascii_case("tree") && !command.eq_ignore_ascii_case("utree") {
        bail!("invalid NEXUS tree command: {command}");
    }
    let tree_def = tree_def.trim().trim_start_matches('*').trim_start();
    let name_end = nexus_name_end(tree_def)?;
    let label_part = &tree_def[..name_end];
    let tree_part = tree_def[name_end..]
        .trim_start()
        .strip_prefix('=')
        .ok_or_else(|| anyhow!("missing '=' after NEXUS tree name"))?;

    // Extract label (can be quoted or unquoted, and may contain asterisk for rooted trees)
    let label = {
        let cleaned_label = label_part.trim().trim_start_matches('*');
        if cleaned_label.is_empty() {
            None
        } else {
            Some(normalize_nexus_token(cleaned_label))
        }
    };

    // Process tree definition
    let mut payload = tree_part.trim();

    // Truncate at the first true statement terminator.
    if let Some(idx) = first_statement_semicolon(payload) {
        payload = &payload[..idx];
    }
    payload = payload.trim();

    // Handle BEAST/FigTree annotations [&R] or other metadata
    while payload.starts_with('[') {
        if let Some(end_idx) = matching_bracket_end(payload) {
            payload = payload[end_idx..].trim_start();
        } else {
            break;
        }
    }

    // Normalise to ensure we have a trailing semicolon, but preserve annotations for downstream parsing
    let newick = normalise_newick(payload);

    Ok((label, newick))
}

fn parse_nexus_translate_statement(statement: &str, translate_map: &mut BTreeMap<String, String>) {
    let mut body = statement.trim();
    if body.len() >= "translate".len() && body[..9].eq_ignore_ascii_case("translate") {
        body = body[9..].trim_start();
    }
    if let Some(idx) = first_statement_semicolon(body) {
        body = &body[..idx];
    }

    for entry in split_unquoted_commas(body) {
        let entry = entry.trim();
        if entry.is_empty() {
            continue;
        }
        let Some((raw_key, raw_value)) = split_once_unquoted_whitespace(entry) else {
            continue;
        };
        let key = normalize_nexus_token(raw_key);
        let value = normalize_nexus_token(raw_value);
        if !key.is_empty() && !value.is_empty() {
            translate_map.insert(key, value);
        }
    }
}

fn apply_translate_map_to_tree(tree: &mut Tree, translate_map: &BTreeMap<String, String>) {
    if translate_map.is_empty() {
        return;
    }
    for node in &mut tree.nodes {
        if !node.is_leaf() {
            continue;
        }
        let Some(name) = node.name.as_ref() else {
            continue;
        };
        if let Some(mapped) = translate_map.get(name) {
            node.name = Some(mapped.clone());
        }
    }
}

fn split_unquoted_commas(s: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0usize;
    let mut in_single = false;
    let mut in_double = false;
    let mut prev = '\0';
    for (i, ch) in s.char_indices() {
        if ch == '\'' && !in_double && prev != '\\' {
            in_single = !in_single;
        } else if ch == '"' && !in_single && prev != '\\' {
            in_double = !in_double;
        } else if ch == ',' && !in_single && !in_double {
            parts.push(&s[start..i]);
            start = i + ch.len_utf8();
        }
        prev = ch;
    }
    if start <= s.len() {
        parts.push(&s[start..]);
    }
    parts
}

fn split_once_unquoted_whitespace(s: &str) -> Option<(&str, &str)> {
    let mut in_single = false;
    let mut in_double = false;
    let mut prev = '\0';
    for (i, ch) in s.char_indices() {
        if ch == '\'' && !in_double && prev != '\\' {
            in_single = !in_single;
        } else if ch == '"' && !in_single && prev != '\\' {
            in_double = !in_double;
        } else if ch.is_whitespace() && !in_single && !in_double {
            let key = &s[..i];
            let value = s[i..].trim_start();
            if !key.is_empty() && !value.is_empty() {
                return Some((key, value));
            }
            return None;
        }
        prev = ch;
    }
    None
}

fn normalize_nexus_token(token: &str) -> String {
    let token = token.trim();
    if token.len() >= 2
        && ((token.starts_with('\'') && token.ends_with('\''))
            || (token.starts_with('"') && token.ends_with('"')))
    {
        let inner = &token[1..token.len() - 1];
        if token.starts_with('\'') {
            return inner.replace("''", "'");
        }
        return inner.replace("\"\"", "\"");
    }
    token.to_string()
}

fn first_statement_semicolon(s: &str) -> Option<usize> {
    let mut offset = 0;
    while offset < s.len() {
        let remaining = &s[offset..];
        let ch = remaining.chars().next()?;
        match ch {
            '[' => offset += matching_bracket_end(remaining)?,
            '\'' | '"' => offset += nexus_name_end(remaining).ok()?,
            ';' => return Some(offset),
            _ => offset += ch.len_utf8(),
        }
    }
    None
}

fn matching_bracket_end(s: &str) -> Option<usize> {
    if !s.starts_with('[') {
        return None;
    }
    let annotation = s.starts_with("[&");
    let mut quote = None;
    let mut escaped = false;
    let mut depth = 0usize;
    for (i, ch) in s.char_indices() {
        if let Some(active) = quote {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == active {
                quote = None;
            }
            continue;
        }
        match ch {
            '\'' | '"' if annotation => quote = Some(ch),
            '[' => depth += 1,
            ']' => {
                depth = depth.checked_sub(1)?;
                if depth == 0 {
                    return Some(i + ch.len_utf8());
                }
            }
            _ => {}
        }
    }
    None
}

// Helper function to process annotations within the Newick string
fn normalise_newick(raw: &str) -> String {
    let mut cleaned = raw.trim().trim_end_matches(';').trim().to_owned();
    cleaned.push(';');
    cleaned
}

#[cfg(test)]
mod annotation_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tree::viewer::TreeViewer;
    use std::path::Path;

    pub(super) fn temp_rtr_path(test_name: &str) -> std::path::PathBuf {
        let nonce = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .expect("system clock after Unix epoch")
            .as_nanos();
        std::env::temp_dir().join(format!(
            "rhaetree-{test_name}-{}-{nonce}.rtr",
            std::process::id()
        ))
    }

    #[test]
    fn detects_format_correctly() {
        assert_eq!(
            detect_format(Path::new("x.nex"), "#NEXUS\nBEGIN TREES;"),
            TreeFileFormat::Nexus
        );
        assert_eq!(
            detect_format(Path::new("x.tre"), "(A:0.1,B:0.2);"),
            TreeFileFormat::Newick
        );
        assert_eq!(
            detect_format(Path::new("x.nex"), "   #nexus   \n"),
            TreeFileFormat::Nexus
        );
        assert_eq!(
            detect_format(Path::new("x.tre"), "[comment]\n(A,B);"),
            TreeFileFormat::Newick
        );
        assert_eq!(
            detect_format(Path::new("x.rtr"), "#NEXUS\nBEGIN TREES;"),
            TreeFileFormat::Rtr
        );
    }

    #[test]
    fn parses_simple_newick() {
        let input = "(A:0.1,B:0.2);";
        let trees = parse_newick(input).unwrap();
        assert_eq!(trees.len(), 1);
        let tree = &trees[0];
        assert_eq!(tree.newick, "(A:0.1,B:0.2);");
        assert_eq!(tree.leaf_count(), 2);
        assert!(tree.root.is_some());
        assert_eq!(tree.nodes.len(), 3);
    }

    #[test]
    fn parses_multiple_newick() {
        let input = "(A:0.1,B:0.2);\n(C:0.3,D:0.4);\n";
        let trees = parse_newick(input).unwrap();
        assert_eq!(trees.len(), 2);
    }

    #[test]
    fn parses_simple_nexus() {
        let input = "#NEXUS\nBEGIN TREES;\nTREE tree1 = [&R] (A:0.1,B:0.2);\nEND;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].label.as_deref(), Some("tree1"));
        assert_eq!(trees[0].leaf_count(), 2);
    }

    #[test]
    fn parses_nexus_with_annotations() {
        let input = "#NEXUS
BEGIN TREES;
    TREE tree1 = [&R] ((A[&rate=0.5]:0.1,B:0.2)[&posterior=0.99]:0.3,C:0.4);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].label.as_deref(), Some("tree1"));
        // Annotations should be stripped from the newick string
        assert!(!trees[0].newick.contains("[&"));
    }

    #[test]
    fn parses_nexus_with_hpd_annotations() {
        let input = "#NEXUS
BEGIN TREES;
    UTREE 1 = (((Sly: 1.108043, (Mtr: 1.025109, (Ppr: 0.931515, Ath: 0.931515) [&95%HPD={0.884857, 0.976439}]: 0.093594) [&95%HPD={1.00855, 1.04577}]: 0.082934) [&95%HPD={1.08281, 1.1334}]: 0.084596, (Atr: 0.501430, ((Bvu: 0.393534, (Sol: 0.277897, (Cqu_subA: 0.074266, Cqu_subB: 0.074266) [&95%HPD={0.0514245, 0.0989838}]: 0.203632) [&95%HPD={0.217687, 0.342218}]: 0.115637) [&95%HPD={0.32271, 0.466057}]: 0.029666, (Ham: 0.335063, ((Sgl_subA: 0.011259, Sgl_subB: 0.011259) [&95%HPD={0.0076616, 0.0151649}]: 0.243167, (Sbi_subA: 0.060486, Sbi_subB: 0.060486) [&95%HPD={0.0417489, 0.0801152}]: 0.193939) [&95%HPD={0.19932, 0.311098}]: 0.080638) [&95%HPD={0.27219, 0.400269}]: 0.088137) [&95%HPD={0.349973, 0.498591}]: 0.078230) [&95%HPD={0.417616, 0.590171}]: 0.691209) [&95%HPD={1.17014, 1.20772}]: 0.343069, Osa: 1.535707) [&95%HPD={1.42368, 1.64135}];
END;";

        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        let tree = &trees[0];

        assert!(tree
            .attribute_catalogue(crate::tree::attributes::AttributeScope::Internal)
            .iter()
            .any(|info| info.key == "95%HPD"));

        let ranges: Vec<(f64, f64)> = tree
            .nodes
            .iter()
            .filter_map(|node| node.numeric_range_attribute("95%HPD"))
            .collect();

        assert!(!ranges.is_empty());

        let has_expected_range = ranges
            .iter()
            .any(|(min, max)| (min - 1.42368).abs() < 1e-5 && (max - 1.64135).abs() < 1e-5);

        assert!(has_expected_range);
    }

    #[test]
    fn parses_nexus_multiline_tree() {
        let input = "#NEXUS
BEGIN TREES;
    TREE tree1 =
        (A:0.1,
         B:0.2);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].label.as_deref(), Some("tree1"));
    }

    #[test]
    fn parses_nexus_with_comments() {
        let input = "#NEXUS
[This is a comment]
BEGIN TREES;
    TREE tree1 = (A:0.1,B:0.2); [inline comment]
    [Another comment]
    TREE tree2 = (C:0.3,D:0.4);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 2);
        assert_eq!(trees[0].label.as_deref(), Some("tree1"));
        assert_eq!(trees[1].label.as_deref(), Some("tree2"));
    }

    #[test]
    fn parses_nexus_utree() {
        let input = "#NEXUS
BEGIN TREES;
    UTREE tree1 = (A:0.1,B:0.2);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].label.as_deref(), Some("tree1"));
    }

    #[test]
    fn handles_quoted_labels() {
        let input = "#NEXUS
BEGIN TREES;
    TREE 'my tree' = (A:0.1,B:0.2);
    TREE \"another tree\" = (C:0.3,D:0.4);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 2);
        assert_eq!(trees[0].label.as_deref(), Some("my tree"));
        assert_eq!(trees[1].label.as_deref(), Some("another tree"));
    }

    #[test]
    fn parses_rtr_settings_block() {
        let input = "#NEXUS
BEGIN TREES;
    TREE tree1 = (A:0.1,B:0.2);
END;
BEGIN RHAETREE;
    set layout.type=\"radial\";
    set painter.branchLineWidth=2.5;
END;";
        let (trees, metadata) = parse_rtr(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(
            metadata.get("layout.type").map(String::as_str),
            Some("radial")
        );
        assert_eq!(
            metadata.get("painter.branchLineWidth").map(String::as_str),
            Some("2.5")
        );
    }

    #[test]
    fn parses_nexus_with_nested_bracket_in_label_annotation() {
        let input = "#NEXUS
BEGIN TREES;
    tree tree_1 = [&R] ((A:0.1,B:0.2)[&label=\"[&label=0.98]\"]:0.3,C:0.4);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].label.as_deref(), Some("tree_1"));
        assert_eq!(trees[0].leaf_count(), 3);
        assert!(trees[0]
            .nodes
            .iter()
            .any(|node| node.label.as_deref() == Some("0.98")));
    }

    #[test]
    fn parses_nexus_with_translate_map() {
        let input = "#NEXUS
BEGIN TREES;
    Translate
        1 Alpha_taxon,
        2 'Beta taxon';
    TREE tree1 = [&R] (1:0.1,2:0.2);
END;";
        let trees = parse_nexus(input).unwrap();
        assert_eq!(trees.len(), 1);

        let mut leaf_names: Vec<String> = trees[0]
            .nodes
            .iter()
            .filter(|n| n.is_leaf())
            .filter_map(|n| n.name.clone())
            .collect();
        leaf_names.sort();

        assert_eq!(
            leaf_names,
            vec!["Alpha_taxon".to_string(), "Beta taxon".to_string()]
        );
    }

    #[test]
    fn save_rtr_round_trips_edited_tip_fields_and_annotations() {
        let mut tree = parse_newick("(A[&rate=0.5]:0.1,B:0.2);").unwrap().remove(0);
        let tip = tree
            .nodes
            .iter_mut()
            .find(|node| node.name.as_deref() == Some("A"))
            .expect("tip A");
        let original_id = tip.id;
        tip.name = Some("Renamed \"tip\", [A]".to_string());
        tip.label = Some("display,label] \"quoted\"".to_string());
        tip.set_attribute(
            "note".to_string(),
            "edited, annotation] \\ path".to_string(),
        );

        let path = temp_rtr_path("edited-tip");
        save_rtr(&path, &[tree], &BTreeMap::new()).unwrap();
        let loaded = load_trees(&path).unwrap();
        let _ = fs::remove_file(&path);

        let tip = loaded.trees[0]
            .nodes
            .iter()
            .find(|node| node.name.as_deref() == Some("Renamed \"tip\", [A]"))
            .expect("renamed tip after reload");
        assert_eq!(tip.id, original_id);
        assert_eq!(tip.label.as_deref(), Some("display,label] \"quoted\""));
        assert_eq!(
            tip.get_attribute("note").map(String::as_str),
            Some("edited, annotation] \\ path")
        );
        assert_eq!(tip.get_numeric_attribute("rate"), Some(0.5));
        assert!(loaded.trees[0]
            .nodes
            .iter()
            .all(|node| !node.attributes.contains_key(SERIALIZED_NODE_ID_ATTRIBUTE)));
    }

    #[test]
    fn serializes_subtree_as_portable_nexus() {
        let tree = parse_newick("((A:1,B:2)AB:3,C:4)Root;").unwrap().remove(0);
        let subtree_root = tree
            .nodes
            .iter()
            .find(|node| node.name.as_deref() == Some("AB"))
            .expect("internal node AB")
            .id;

        let nexus = serialize_subtree_nexus(&tree, subtree_root).unwrap();

        assert_eq!(
            nexus,
            "#NEXUS\n\nBEGIN TREES;\n\tTREE subtree = [&R] (A:1,B:2)AB:3;\nEND;\n"
        );
        let trees = parse_nexus(&nexus).unwrap();
        assert_eq!(trees.len(), 1);
        assert_eq!(trees[0].leaf_count(), 2);
    }

    #[test]
    fn serializes_selected_tip_as_readable_nexus() {
        let tree = parse_newick("('Tip; A'[&rate=0.5]:1,B:2);")
            .unwrap()
            .remove(0);
        let selected_tip = tree.external_nodes()[0];

        let nexus = serialize_subtree_nexus(&tree, selected_tip.id).unwrap();
        let trees = parse_nexus(&nexus).unwrap();
        let tips = trees[0].external_nodes();

        assert_eq!(tips.len(), 1);
        assert_eq!(tips[0].name.as_deref(), Some("Tip; A"));
        assert_eq!(tips[0].length, Some(1.0));
        assert_eq!(tips[0].get_numeric_attribute("rate"), Some(0.5));
    }

    #[test]
    fn save_rtr_round_trips_rerooted_topology_and_node_ids() {
        let tree = parse_newick("(((A:1,B:1)AB:1,C:1)ABC:1,D:1)Root;")
            .unwrap()
            .remove(0);
        let reroot_target = tree
            .nodes
            .iter()
            .find(|node| node.name.as_deref() == Some("C"))
            .expect("tip C")
            .id;
        let mut viewer = TreeViewer::new();
        viewer.set_trees(vec![tree]);
        viewer.reroot_at_branch(reroot_target);
        let expected = viewer.current_tree().expect("rerooted tree").clone();
        let expected_root = &expected.nodes[expected.root.expect("virtual root")];
        assert_eq!(expected_root.name, None);
        assert_eq!(expected_root.label, None);

        let path = temp_rtr_path("reroot");
        let mut settings = BTreeMap::new();
        settings.insert(
            format!("override.branch.{reroot_target}"),
            "#112233FF".to_string(),
        );
        save_rtr(&path, viewer.trees(), &settings).unwrap();
        let saved = fs::read_to_string(&path).unwrap();
        assert!(!saved.contains("__virtual_root__"));
        let loaded = load_trees(&path).unwrap();
        let _ = fs::remove_file(&path);
        let actual = &loaded.trees[0];

        assert_eq!(actual.root, expected.root);
        assert_eq!(actual.nodes.len(), expected.nodes.len());
        for (actual_node, expected_node) in actual.nodes.iter().zip(&expected.nodes) {
            assert_eq!(actual_node.id, expected_node.id);
            assert_eq!(actual_node.name, expected_node.name);
            assert_eq!(actual_node.parent, expected_node.parent);
            assert_eq!(actual_node.children, expected_node.children);
            assert_eq!(actual_node.length, expected_node.length);
        }
        assert_eq!(
            loaded
                .metadata
                .get(&format!("override.branch.{reroot_target}"))
                .map(String::as_str),
            Some("#112233FF")
        );
    }
}
