use std::collections::{HashMap, HashSet};

use eframe::egui::{self, Align2, Color32, Pos2, Rect};
use font_kit::family_name::FamilyName;
use font_kit::properties::Properties;
use font_kit::source::SystemSource;
use fontdue::layout::{CoordinateSystem, GlyphRasterConfig, Layout, LayoutSettings, TextStyle};
use fontdue::{Font, FontSettings};
use tiny_skia::{
    Color, FillRule, LineCap, Paint, PathBuilder, Pixmap, Stroke, StrokeDash, Transform,
};

use crate::tree::layout::TreeLayout;
use crate::tree::painter::{TipLabelHit, TreePainter};
use crate::tree::scene_graph::{build_tree_scene, SceneLayer, ScenePrimitive, TreeSceneGraph};
use crate::tree::viewer::SelectionMode;
use crate::tree::{NodeId, Tree};

pub struct SkiaRenderOutput {
    pub image: egui::ColorImage,
    pub tip_label_hits: Vec<TipLabelHit>,
}

const MAX_CACHED_GLYPHS: usize = 4096;

struct CachedGlyph {
    width: usize,
    height: usize,
    bitmap: Vec<u8>,
}

pub struct SkiaTreeRenderer {
    text_font: Option<Font>,
    text_layout: Layout,
    glyph_cache: HashMap<GlyphRasterConfig, CachedGlyph>,
}

impl Default for SkiaTreeRenderer {
    fn default() -> Self {
        Self::new()
    }
}

impl SkiaTreeRenderer {
    pub fn new() -> Self {
        let text_font = load_system_sans_font();
        if text_font.is_none() {
            log::warn!("SkiaTreeRenderer: failed to load system sans-serif font — text labels will not render");
        }
        Self {
            text_font,
            text_layout: Layout::new(CoordinateSystem::PositiveYDown),
            glyph_cache: HashMap::new(),
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub fn render(
        &mut self,
        tree: &Tree,
        layout: &TreeLayout,
        painter: &TreePainter,
        selected_nodes: &HashSet<NodeId>,
        selected_tips: &HashSet<NodeId>,
        rect: Rect,
        canvas_inner: Rect,
        transform_inner: Rect,
        stroke_scale: f32,
        selection_mode: Option<SelectionMode>,
        scene_layer: SceneLayer,
        pixels_per_point: f32,
        resolution_scale: f32,
    ) -> Result<SkiaRenderOutput, String> {
        let scene = build_tree_scene(
            tree,
            layout,
            painter,
            selected_nodes,
            selected_tips,
            rect,
            canvas_inner,
            transform_inner,
            stroke_scale,
            selection_mode,
            scene_layer,
        );
        self.render_scene_to_image(&scene, pixels_per_point, resolution_scale)
    }

    pub fn render_scene_to_image(
        &mut self,
        scene: &TreeSceneGraph,
        pixels_per_point: f32,
        resolution_scale: f32,
    ) -> Result<SkiaRenderOutput, String> {
        // The caller may need a very small scale to fit a device's texture limit.
        let ppp = pixels_per_point.max(1.0) * resolution_scale;
        if !ppp.is_finite() || ppp <= 0.0 {
            return Err("Invalid Skia raster scale".to_string());
        }
        let width_px = ((scene.size.x * ppp).round().max(1.0)) as u32;
        let height_px = ((scene.size.y * ppp).round().max(1.0)) as u32;

        if scene.primitives.is_empty() {
            return Ok(SkiaRenderOutput {
                image: egui::ColorImage::new(
                    [width_px as usize, height_px as usize],
                    vec![Color32::TRANSPARENT; (width_px as usize) * (height_px as usize)],
                ),
                tip_label_hits: scene.tip_label_hits.clone(),
            });
        }

        let mut pixmap = Pixmap::new(width_px, height_px)
            .ok_or_else(|| "Failed to create Skia pixmap".to_string())?;

        for primitive in &scene.primitives {
            render_primitive(
                &mut pixmap,
                primitive,
                ppp,
                self.text_font.as_ref(),
                &mut self.text_layout,
                &mut self.glyph_cache,
                width_px,
                height_px,
            );
        }

        Ok(SkiaRenderOutput {
            image: egui::ColorImage::from_rgba_premultiplied(
                [width_px as usize, height_px as usize],
                pixmap.data(),
            ),
            tip_label_hits: scene.tip_label_hits.clone(),
        })
    }
}

fn load_system_sans_font() -> Option<Font> {
    let source = SystemSource::new();
    let handle = source
        .select_best_match(&[FamilyName::SansSerif], &Properties::new())
        .ok()?;
    let font = handle.load().ok()?;
    let font_data = font.copy_font_data()?;
    Font::from_bytes(font_data.as_ref().clone(), FontSettings::default()).ok()
}

#[allow(clippy::too_many_arguments)]
fn render_primitive(
    pixmap: &mut Pixmap,
    primitive: &ScenePrimitive,
    ppp: f32,
    text_font: Option<&Font>,
    text_layout: &mut Layout,
    glyph_cache: &mut HashMap<GlyphRasterConfig, CachedGlyph>,
    width_px: u32,
    height_px: u32,
) {
    let max_x_px = width_px as f32;
    let max_y_px = height_px as f32;
    match primitive {
        ScenePrimitive::FillRect { rect, color } => {
            let rx = rect.min.x * ppp;
            let ry = rect.min.y * ppp;
            let rw = (rect.width() * ppp).max(0.0);
            let rh = (rect.height() * ppp).max(0.0);
            if rx + rw < 0.0 || ry + rh < 0.0 || rx > max_x_px || ry > max_y_px {
                return;
            }
            let Some(ts_rect) = tiny_skia::Rect::from_xywh(rx, ry, rw, rh) else {
                return;
            };
            let mut paint = Paint::default();
            paint.set_color(to_skia_color(*color));
            pixmap.fill_rect(ts_rect, &paint, Transform::identity(), None);
        }
        ScenePrimitive::FillCircle {
            center,
            radius,
            color,
        } => {
            let cx = center.x * ppp;
            let cy = center.y * ppp;
            let r = (radius * ppp).max(0.5);
            if cx + r < 0.0 || cy + r < 0.0 || cx - r > max_x_px || cy - r > max_y_px {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.push_circle(cx, cy, r);
            if let Some(path) = pb.finish() {
                let mut paint = Paint::default();
                paint.set_color(to_skia_color(*color));
                pixmap.fill_path(
                    &path,
                    &paint,
                    FillRule::Winding,
                    Transform::identity(),
                    None,
                );
            }
        }
        ScenePrimitive::FillPolygon { points, color } => {
            if points.len() < 3 {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.move_to(points[0].x * ppp, points[0].y * ppp);
            for p in points.iter().skip(1) {
                pb.line_to(p.x * ppp, p.y * ppp);
            }
            pb.close();
            if let Some(path) = pb.finish() {
                let mut paint = Paint::default();
                paint.set_color(to_skia_color(*color));
                pixmap.fill_path(
                    &path,
                    &paint,
                    FillRule::Winding,
                    Transform::identity(),
                    None,
                );
            }
        }
        ScenePrimitive::FillSector {
            center,
            inner_radius,
            outer_radius,
            start_angle,
            end_angle,
            color,
        } => {
            let points = annular_sector_points(
                *center,
                *inner_radius,
                *outer_radius,
                *start_angle,
                *end_angle,
                ppp,
            );
            if points.len() < 3 {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.move_to(points[0].x, points[0].y);
            for p in points.iter().skip(1) {
                pb.line_to(p.x, p.y);
            }
            pb.close();
            if let Some(path) = pb.finish() {
                let mut paint = Paint::default();
                paint.set_color(to_skia_color(*color));
                pixmap.fill_path(
                    &path,
                    &paint,
                    FillRule::Winding,
                    Transform::identity(),
                    None,
                );
            }
        }
        ScenePrimitive::StrokeLine { from, to, style } => {
            let x0 = from.x * ppp;
            let y0 = from.y * ppp;
            let x1 = to.x * ppp;
            let y1 = to.y * ppp;
            let pad = (style.width * ppp).max(1.0);
            if x0.max(x1) + pad < 0.0
                || y0.max(y1) + pad < 0.0
                || x0.min(x1) - pad > max_x_px
                || y0.min(y1) - pad > max_y_px
            {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.move_to(x0, y0);
            pb.line_to(x1, y1);
            if let Some(path) = pb.finish() {
                stroke_path(pixmap, &path, style, ppp);
            }
        }
        ScenePrimitive::StrokePolyline { points, style } => {
            if points.len() < 2 {
                return;
            }
            let pad = (style.width * ppp).max(1.0);
            let mut min_x = f32::INFINITY;
            let mut min_y = f32::INFINITY;
            let mut max_x = f32::NEG_INFINITY;
            let mut max_y = f32::NEG_INFINITY;
            for p in points {
                let px = p.x * ppp;
                let py = p.y * ppp;
                min_x = min_x.min(px);
                min_y = min_y.min(py);
                max_x = max_x.max(px);
                max_y = max_y.max(py);
            }
            if max_x + pad < 0.0 || max_y + pad < 0.0 || min_x - pad > max_x_px || min_y - pad > max_y_px {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.move_to(points[0].x * ppp, points[0].y * ppp);
            for p in points.iter().skip(1) {
                pb.line_to(p.x * ppp, p.y * ppp);
            }
            if let Some(path) = pb.finish() {
                stroke_path(pixmap, &path, style, ppp);
            }
        }
        ScenePrimitive::StrokeCircularBranch {
            child,
            center,
            radius,
            start_angle,
            end_angle,
            style,
        } => {
            let shoulder = Pos2::new(
                center.x + radius * start_angle.cos(),
                center.y + radius * start_angle.sin(),
            );
            let mut pb = PathBuilder::new();
            pb.move_to(child.x * ppp, child.y * ppp);
            pb.line_to(shoulder.x * ppp, shoulder.y * ppp);
            if let Some(path) = pb.finish() {
                stroke_path(pixmap, &path, style, ppp);
            }

            let arc_points = arc_points(*center, *radius, *start_angle, *end_angle, ppp);
            if arc_points.len() < 2 {
                return;
            }
            let mut pb = PathBuilder::new();
            pb.move_to(arc_points[0].x, arc_points[0].y);
            for p in arc_points.iter().skip(1) {
                pb.line_to(p.x, p.y);
            }
            if let Some(path) = pb.finish() {
                stroke_path(pixmap, &path, style, ppp);
            }
        }
        ScenePrimitive::Text {
            text,
            anchor,
            angle,
            align,
            size,
            color,
        } => {
            let Some(font) = text_font else {
                return;
            };
            render_text(
                pixmap,
                font,
                text_layout,
                glyph_cache,
                text,
                *anchor,
                *angle,
                *align,
                *size,
                *color,
                ppp,
                width_px,
                height_px,
            );
        }
    }
}

fn stroke_path(
    pixmap: &mut Pixmap,
    path: &tiny_skia::Path,
    style: &crate::tree::scene_graph::StrokeStyle,
    ppp: f32,
) {
    let mut paint = Paint::default();
    paint.set_color(to_skia_color(style.color));

    let mut stroke = Stroke::default();
    stroke.width = (style.width * ppp).max(1.0);
    stroke.line_cap = LineCap::Round;
    if let Some((dash, gap)) = style.dash {
        stroke.dash = StrokeDash::new(vec![(dash * ppp).max(1.0), (gap * ppp).max(1.0)], 0.0);
    }

    pixmap.stroke_path(path, &paint, &stroke, Transform::identity(), None);
}

fn to_skia_color(color: Color32) -> Color {
    Color::from_rgba8(color.r(), color.g(), color.b(), color.a())
}

fn arc_points(center: Pos2, radius: f32, start_angle: f32, end_angle: f32, ppp: f32) -> Vec<Pos2> {
    let radius_px = (radius * ppp).abs();
    let delta = end_angle - start_angle;
    let steps = ((delta.abs() * radius_px / 2.0).ceil() as usize).clamp(12, 320);

    let mut points = Vec::with_capacity(steps + 1);
    for i in 0..=steps {
        let t = i as f32 / steps as f32;
        let a = start_angle + delta * t;
        points.push(Pos2::new(
            (center.x + radius * a.cos()) * ppp,
            (center.y + radius * a.sin()) * ppp,
        ));
    }
    points
}

fn annular_sector_points(
    center: Pos2,
    inner_radius: f32,
    outer_radius: f32,
    start_angle: f32,
    end_angle: f32,
    ppp: f32,
) -> Vec<Pos2> {
    let outer = arc_points(center, outer_radius, start_angle, end_angle, ppp);
    let mut inner = arc_points(center, inner_radius, end_angle, start_angle, ppp);
    let mut points = Vec::with_capacity(outer.len() + inner.len());
    points.extend(outer);
    points.append(&mut inner);
    points
}

#[inline]
fn get_or_rasterize_glyph<'a>(
    font: &Font,
    cache: &'a mut HashMap<GlyphRasterConfig, CachedGlyph>,
    key: GlyphRasterConfig,
) -> &'a CachedGlyph {
    if !cache.contains_key(&key) {
        if cache.len() >= MAX_CACHED_GLYPHS {
            cache.clear();
        }
        let (metrics, bitmap) = font.rasterize_config(key);
        cache.insert(
            key,
            CachedGlyph {
                width: metrics.width,
                height: metrics.height,
                bitmap,
            },
        );
    }
    cache.get(&key).expect("glyph just inserted")
}

#[allow(clippy::too_many_arguments)]
fn render_text(
    pixmap: &mut Pixmap,
    font: &Font,
    layout: &mut Layout,
    glyph_cache: &mut HashMap<GlyphRasterConfig, CachedGlyph>,
    text: &str,
    anchor: Pos2,
    angle: f32,
    align: Align2,
    size: f32,
    color: Color32,
    ppp: f32,
    width_px: u32,
    height_px: u32,
) {
    if text.is_empty() || color.a() == 0 {
        return;
    }

    let px = (size * ppp).max(6.0);
    let ax = anchor.x * ppp;
    let ay = anchor.y * ppp;

    // Conservative bounding-box rejection before shaping/rasterizing off-tile labels.
    let max_extent = (text.chars().count() as f32 + 2.0) * px;
    if ax + max_extent < 0.0
        || ay + max_extent < 0.0
        || ax - max_extent > width_px as f32
        || ay - max_extent > height_px as f32
    {
        return;
    }

    layout.reset(&LayoutSettings::default());
    layout.append(&[font], &TextStyle::new(text, px, 0));

    let glyphs = layout.glyphs();
    if glyphs.is_empty() {
        return;
    }

    let mut min_x = f32::INFINITY;
    let mut min_y = f32::INFINITY;
    let mut max_x = f32::NEG_INFINITY;
    let mut max_y = f32::NEG_INFINITY;
    for g in glyphs {
        if g.width == 0 || g.height == 0 {
            continue;
        }
        min_x = min_x.min(g.x);
        min_y = min_y.min(g.y);
        max_x = max_x.max(g.x + g.width as f32);
        max_y = max_y.max(g.y + g.height as f32);
    }

    if !min_x.is_finite() || !min_y.is_finite() || !max_x.is_finite() || !max_y.is_finite() {
        return;
    }

    let text_w = (max_x - min_x).max(1.0);
    let text_h = (max_y - min_y).max(1.0);
    let anchor_local = match align {
        Align2::LEFT_CENTER => (0.0_f32, text_h * 0.5),
        Align2::RIGHT_CENTER => (text_w, text_h * 0.5),
        _ => (text_w * 0.5, text_h * 0.5),
    };

    let width = width_px as usize;
    let height = height_px as usize;
    let data = pixmap.data_mut();

    // Fast integer path for horizontal (unrotated) labels — the common case for
    // rectangular, slanted, and cladogram layouts.
    if angle.abs() < 1e-4 {
        let origin_x = ax - anchor_local.0;
        let origin_y = ay - anchor_local.1;
        if origin_x + text_w < 0.0
            || origin_y + text_h < 0.0
            || origin_x >= width_px as f32
            || origin_y >= height_px as f32
        {
            return;
        }

        let cr = color.r() as u32;
        let cg = color.g() as u32;
        let cb = color.b() as u32;
        let ca = color.a() as u32;

        for g in glyphs {
            if g.width == 0 || g.height == 0 {
                continue;
            }
            let cached = get_or_rasterize_glyph(font, glyph_cache, g.key);
            if cached.width == 0 || cached.height == 0 {
                continue;
            }

            let dst_x0 = (origin_x + (g.x - min_x)).round() as i32;
            let dst_y0 = (origin_y + (g.y - min_y)).round() as i32;
            let gw = cached.width as i32;
            let gh = cached.height as i32;

            let x_start = (-dst_x0).max(0);
            let y_start = (-dst_y0).max(0);
            let x_end = gw.min(width_px as i32 - dst_x0);
            let y_end = gh.min(height_px as i32 - dst_y0);
            if x_start >= x_end || y_start >= y_end {
                continue;
            }

            let bitmap = &cached.bitmap;
            let g_stride = cached.width;
            for gy in y_start..y_end {
                let src_row = (gy as usize) * g_stride;
                let dst_row = ((dst_y0 + gy) as usize) * width;
                for gx in x_start..x_end {
                    let cov = bitmap[src_row + gx as usize] as u32;
                    if cov == 0 {
                        continue;
                    }
                    let src_a = if ca == 255 {
                        cov
                    } else {
                        (cov * ca + 127) / 255
                    };
                    if src_a == 0 {
                        continue;
                    }

                    let idx = (dst_row + (dst_x0 + gx) as usize) * 4;
                    let dst_a = data[idx + 3] as u32;
                    if dst_a == 0 {
                        data[idx] = ((cr * src_a + 127) / 255) as u8;
                        data[idx + 1] = ((cg * src_a + 127) / 255) as u8;
                        data[idx + 2] = ((cb * src_a + 127) / 255) as u8;
                        data[idx + 3] = src_a as u8;
                    } else {
                        let inv_a = 255 - src_a;
                        let sr = (cr * src_a + 127) / 255;
                        let sg = (cg * src_a + 127) / 255;
                        let sb = (cb * src_a + 127) / 255;
                        data[idx] = (sr + (data[idx] as u32 * inv_a + 127) / 255).min(255) as u8;
                        data[idx + 1] =
                            (sg + (data[idx + 1] as u32 * inv_a + 127) / 255).min(255) as u8;
                        data[idx + 2] =
                            (sb + (data[idx + 2] as u32 * inv_a + 127) / 255).min(255) as u8;
                        data[idx + 3] = (src_a + (dst_a * inv_a + 127) / 255).min(255) as u8;
                    }
                }
            }
        }
        return;
    }

    let cos_a = angle.cos();
    let sin_a = angle.sin();
    let color_r = color.r() as f32 / 255.0;
    let color_g = color.g() as f32 / 255.0;
    let color_b = color.b() as f32 / 255.0;
    let color_a = color.a() as f32 / 255.0;

    for g in glyphs {
        if g.width == 0 || g.height == 0 {
            continue;
        }

        let cached = get_or_rasterize_glyph(font, glyph_cache, g.key);
        if cached.width == 0 || cached.height == 0 {
            continue;
        }

        let gx = g.x - min_x;
        let gy = g.y - min_y;

        for y in 0..cached.height {
            let row = y * cached.width;
            let local_y = gy + y as f32 + 0.5;
            let dy = local_y - anchor_local.1;
            let row_world_x_base = ax - dy * sin_a;
            let row_world_y_base = ay + dy * cos_a;
            for x in 0..cached.width {
                let cov_u8 = cached.bitmap[row + x];
                if cov_u8 == 0 {
                    continue;
                }
                let src_a = color_a * (cov_u8 as f32 / 255.0);

                // Sample at pixel center for better rotation stability.
                let dx = (gx + x as f32 + 0.5) - anchor_local.0;
                let world_x = row_world_x_base + dx * cos_a;
                let world_y = row_world_y_base + dx * sin_a;

                // Bilinear splat to avoid pinholes on rotated glyph strokes.
                let x0 = world_x.floor();
                let y0 = world_y.floor();
                let fx = world_x - x0;
                let fy = world_y - y0;

                let x0i = x0 as i32;
                let y0i = y0 as i32;

                blend_pixel_premultiplied(
                    data,
                    width,
                    height,
                    x0i,
                    y0i,
                    color_r,
                    color_g,
                    color_b,
                    src_a * (1.0 - fx) * (1.0 - fy),
                );
                blend_pixel_premultiplied(
                    data,
                    width,
                    height,
                    x0i + 1,
                    y0i,
                    color_r,
                    color_g,
                    color_b,
                    src_a * fx * (1.0 - fy),
                );
                blend_pixel_premultiplied(
                    data,
                    width,
                    height,
                    x0i,
                    y0i + 1,
                    color_r,
                    color_g,
                    color_b,
                    src_a * (1.0 - fx) * fy,
                );
                blend_pixel_premultiplied(
                    data,
                    width,
                    height,
                    x0i + 1,
                    y0i + 1,
                    color_r,
                    color_g,
                    color_b,
                    src_a * fx * fy,
                );
            }
        }
    }
}

#[inline]
#[allow(clippy::too_many_arguments)]
fn blend_pixel_premultiplied(
    data: &mut [u8],
    width: usize,
    height: usize,
    x: i32,
    y: i32,
    color_r: f32,
    color_g: f32,
    color_b: f32,
    src_a: f32,
) {
    if src_a <= 0.0 || x < 0 || y < 0 {
        return;
    }
    let xu = x as usize;
    let yu = y as usize;
    if xu >= width || yu >= height {
        return;
    }
    let idx = (yu * width + xu) * 4;
    let inv_a = 1.0 - src_a;

    let dst_r = data[idx] as f32 / 255.0;
    let dst_g = data[idx + 1] as f32 / 255.0;
    let dst_b = data[idx + 2] as f32 / 255.0;
    let dst_a = data[idx + 3] as f32 / 255.0;

    let out_r = color_r * src_a + dst_r * inv_a;
    let out_g = color_g * src_a + dst_g * inv_a;
    let out_b = color_b * src_a + dst_b * inv_a;
    let out_a = src_a + dst_a * inv_a;

    data[idx] = (out_r.clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
    data[idx + 1] = (out_g.clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
    data[idx + 2] = (out_b.clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
    data[idx + 3] = (out_a.clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
}
