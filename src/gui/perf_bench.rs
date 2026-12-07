use std::hint::black_box;
use std::time::{Duration, Instant};

use clap::Parser;

use super::*;
use crate::tree::{NodeId, Tree, TreeNode};

fn build_balanced_tree(tip_count: usize) -> Tree {
    let total_nodes = tip_count * 2 - 1;
    let mut nodes: Vec<TreeNode> = Vec::with_capacity(total_nodes);

    fn build_rec(
        nodes: &mut Vec<TreeNode>,
        parent: Option<NodeId>,
        start: usize,
        end: usize,
    ) -> NodeId {
        let id = nodes.len();
        let is_leaf = end - start == 1;
        let name = if is_leaf {
            Some(format!("Taxon_{start:05}"))
        } else {
            None
        };
        let mut node = TreeNode::new(id, name, parent.map(|_| 0.05 + (id % 7) as f64 * 0.01));
        node.parent = parent;
        if is_leaf {
            node.set_attribute("host".to_string(), format!("host_{}", start % 8));
            node.set_attribute("region".to_string(), format!("region_{}", start % 5));
        } else {
            node.set_attribute(
                "posterior".to_string(),
                format!("{:.3}", 0.5 + (id % 50) as f64 * 0.01),
            );
        }
        nodes.push(node);

        if !is_leaf {
            let mid = start + (end - start) / 2;
            let left = build_rec(nodes, Some(id), start, mid);
            let right = build_rec(nodes, Some(id), mid, end);
            nodes[id].children.push(left);
            nodes[id].children.push(right);
        }
        id
    }

    let root = build_rec(&mut nodes, None, 0, tip_count);
    let phylo = phylotree::tree::Tree::new();
    let mut tree = Tree::new(0, Some(format!("bench_{tip_count}")), String::new(), phylo);
    tree.root = Some(root);
    tree.nodes = nodes;
    tree
}

fn bench_avg<F: FnMut()>(iters: usize, mut f: F) -> Duration {
    // One warmup iteration
    f();
    let start = Instant::now();
    for _ in 0..iters {
        f();
    }
    start.elapsed() / (iters as u32)
}

fn make_gui_with_tree(tree: Tree) -> (egui::Context, FigTreeGui) {
    let context = egui::Context::default();
    let cc = eframe::CreationContext::_new_kittest(context.clone());
    let config = AppConfig::parse_from(["rhaeTree", "--headless"]);
    let mut app = FigTreeGui::new(&cc, config);
    app.tree_viewer.set_trees(vec![tree]);
    app.invalidate_layer_caches();
    (context, app)
}

fn draw_once(context: &egui::Context, app: &mut FigTreeGui) {
    let _ = context.run(
        egui::RawInput {
            screen_rect: Some(egui::Rect::from_min_size(
                egui::Pos2::ZERO,
                egui::vec2(1280.0, 800.0),
            )),
            ..Default::default()
        },
        |ctx| {
            egui::CentralPanel::default().show(ctx, |ui| {
                egui::ScrollArea::both()
                    .auto_shrink([false, false])
                    .show(ui, |ui| app.draw_tree_canvas(ui));
            });
        },
    );
}

fn settle_canvas(context: &egui::Context, app: &mut FigTreeGui) {
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        app.view_settle_at = None;
        draw_once(context, app);
        if app.base_tree_texture.is_some()
            && app.decor_tree_texture.is_some()
            && app.interaction_tree_texture.is_some()
            && !app.render_worker.is_busy()
        {
            return;
        }
        assert!(Instant::now() < deadline, "canvas settle timed out");
        std::thread::sleep(Duration::from_millis(2));
    }
}

#[test]
#[ignore = "performance benchmark: run with `cargo test --release --offline perf_bench -- --ignored --nocapture`"]
fn run_perf_benchmarks() {
    println!("\n=== rhaeTree Release Benchmarks ===");
    for &tips in &[1_000usize, 10_000, 50_000] {
        let tree = build_balanced_tree(tips);
        let small_clade_root = tree
            .nodes
            .iter()
            .find(|n| !n.is_leaf() && n.children.iter().all(|&c| tree.nodes[c].is_leaf()))
            .map(|n| n.id)
            .unwrap();

        let (ctx, mut app) = make_gui_with_tree(tree.clone());

        // 1. Render signature checks (3 layers as evaluated per frame)
        let sig_iters = if tips >= 50_000 { 10 } else { 50 };
        let sig_time = bench_avg(sig_iters, || {
            let tree_ref = app.tree_viewer.current_tree().unwrap();
            let b = app.base_render_signature(tree_ref, 1200.0, 720.0, None);
            let d = app.decor_render_signature(tree_ref, 1200.0, 720.0, None);
            let i = app.interaction_render_signature(tree_ref, 1200.0, 720.0, None);
            black_box((b, d, i));
        });

        // 2. Display tree + layout retrieval (simulating repeated interaction/hit-test access)
        let layout_iters = if tips >= 50_000 { 5 } else { 30 };
        let layout_time = bench_avg(layout_iters, || {
            let res = app.build_display_tree_layout();
            black_box(res.is_some());
        });

        // 3. Undo state capture
        let undo_iters = if tips >= 50_000 { 10 } else { 50 };
        let undo_time = bench_avg(undo_iters, || {
            let state = app.capture_edit_state();
            black_box(&state.tree_viewer);
        });

        // 4. TreeViewer::set_trees
        let load_iters = if tips >= 50_000 { 5 } else { 20 };
        let load_time = bench_avg(load_iters, || {
            let mut viewer = TreeViewer::new();
            viewer.set_trees(vec![tree.clone()]);
            black_box(viewer.tree_count());
        });

        // 5. Copy small subtree (2-leaf clade inside full tree)
        let copy_iters = if tips >= 50_000 { 50 } else { 200 };
        let copy_time = bench_avg(copy_iters, || {
            let s = io::serialize_subtree_nexus(&tree, small_clade_root).unwrap();
            black_box(s.len());
        });

        // 6. Idle canvas frame (settled) + selection change frame (for 1k & 10k; skip 50k full raster if huge)
        let (idle_frame_time, select_frame_time, skia_decor_time) = if tips <= 10_000 {
            settle_canvas(&ctx, &mut app);
            let frame_iters = if tips >= 10_000 { 10 } else { 30 };
            let idle = bench_avg(frame_iters, || {
                draw_once(&ctx, &mut app);
            });

            let mut toggle = false;
            let select = bench_avg(frame_iters, || {
                toggle = !toggle;
                let target = if toggle { small_clade_root } else { 1 };
                app.tree_viewer.select_branch_node(target);
                draw_once(&ctx, &mut app);
            });

            // Skia decor scene rasterization (label-heavy)
            let (disp_tree, disp_layout) = app.build_display_tree_layout().unwrap();
            let rect = egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(1200.0, 720.0));
            let inner = rect.shrink2(egui::vec2(40.0, 30.0));
            let empty = HashSet::new();
            let decor_scene = build_tree_scene(
                &disp_tree,
                &disp_layout,
                &app.tree_painter,
                &empty,
                &empty,
                rect,
                inner,
                inner,
                1.0,
                Some(SelectionMode::Nodes),
                SceneLayer::Decor,
            );
            let mut renderer = SkiaTreeRenderer::new();
            let skia_iters = if tips >= 10_000 { 3 } else { 10 };
            let skia_decor = bench_avg(skia_iters, || {
                let out = renderer
                    .render_scene_to_image(&decor_scene, 2.0, 1.0)
                    .unwrap();
                black_box(out.image.pixels.len());
            });
            (Some(idle), Some(select), Some(skia_decor))
        } else {
            (None, None, None)
        };

        println!("\n--- {tips} tips ({} nodes) ---", tree.nodes.len());
        println!("  signatures (3 layers):     {:>9.3} ms", sig_time.as_secs_f64() * 1000.0);
        println!("  display_tree_layout:       {:>9.3} ms", layout_time.as_secs_f64() * 1000.0);
        println!("  undo capture_edit_state:   {:>9.3} ms", undo_time.as_secs_f64() * 1000.0);
        println!("  TreeViewer::set_trees:     {:>9.3} ms", load_time.as_secs_f64() * 1000.0);
        println!("  copy small subtree NEXUS:  {:>9.3} ms", copy_time.as_secs_f64() * 1000.0);
        if let Some(t) = idle_frame_time {
            println!("  idle draw_tree_canvas:     {:>9.3} ms", t.as_secs_f64() * 1000.0);
        }
        if let Some(t) = select_frame_time {
            println!("  select+draw_tree_canvas:   {:>9.3} ms", t.as_secs_f64() * 1000.0);
        }
        if let Some(t) = skia_decor_time {
            println!("  skia decor raster (2x):    {:>9.3} ms", t.as_secs_f64() * 1000.0);
        }
    }
}
