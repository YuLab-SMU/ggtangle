# ggtangle 0.1.7.001

+ `ggplot.igraph()` now honors user `mapping` aesthetics and `environment` instead of discarding them, and `graph_layout()` accepts 2-column numeric coordinate matrices/data.frames directly (2026-12-30, Wed)
+ `geom_edge()` preserves user aesthetics (`color`, `alpha`, `linetype`, `linewidth`, `tooltip`) on `ggfun::geom_bezier` circular arcs (`cnetplot(..., circular = TRUE, curvature = 0.2, color_edge = "category")`), filters zero-length/self-loop chords in `style = "curve"`, and keeps directed arrowheads pointing from source to target under `orient_edge_curvature()` (2026-12-30, Wed)
+ `ggplot_build.ggtangle()` filters cross-panel edges via function-valued layer `data` before scale training without mutating the source plot, fixing faceted networks with discrete edge aesthetics, `style = "elbow"`, `geom_edge_text()`, expression facets, and `scales = "free"` on `ggplot2 4.0` S7 layers (2026-12-30, Wed)
+ `get_edge_plot_data()` handles 0-edge/isolated-node graphs without `-Inf` warnings, matches named edges against canonical `name` before `label`, and tracks `.ggtangle_id` across reordered node tables; `layout_fishbone()` precomputes an `O(E)` edge-label lookup compatible with both `igraph` 1.x and 2.x; `layout_linear()`, `subset_cnet_list(showCategory = 0)`, and `geom_cnet_label()` handle degenerate inputs cleanly (2026-12-30, Wed)
+ vectorized `elbow_edge_data()`, `circular_bezier_edges()`, and `list2df()` by removing per-edge `lapply` + `rbind` and `order()` bottlenecks (2026-12-30, Wed)

# ggtangle 0.1.7

+ `get_graph()` extracts the igraph object behind a ggtangle network plot with the drawn layout stored as `x`/`y` vertex attributes, and `write_network()` writes it to GraphML or DOT (2026-12-10, Thu)
+ `drag_network()` now obtains its graph through `get_graph()` instead of the stale `attr(p$data, "graph")` lookup, which returned `NULL` for ggtangle plots (2026-12-10, Thu)
+ `graph_layout()` and `layout_xy()` expose layout computation; `ggplot.igraph()` uses stored `x`/`y` vertex attributes when `layout` is omitted, and an explicitly supplied `layout` now takes precedence instead of being silently overwritten by those attributes (2026-12-03, Thu)
+ `geom_edge()` supports `style = "segment"`, `"curve"` and `"elbow"`; elbow paths carry the arrowhead on the final segment, and `bend`/`bend_spread` control the shared run (2026-12-03, Thu)
+ `geom_edge(trim = "node")` stops both endpoints at an elliptical node boundary using `rx`/`ry` vertex attributes, so arrowheads no longer overlap glyph nodes (2026-12-03, Thu)
+ faceted network plots only draw an edge inside the panel that contains both endpoints, independent of whether the facet is added before or after `geom_edge()`; edge labels follow the same rule (2026-12-03, Thu)
+ `get_igraph_layout()` resolves `layout_fishbone()` and `layout_cnet_category_rail()` by name, and layout names such as `"circular"`/`"linear"` are handled by the same code path (2026-12-03, Thu)
+ `cnetplot(showCategory = c(...))` no longer coerces the selection to logical, and interactive edge layers now keep user aesthetics (`tooltip`, `label`) alongside the edge `data_id` (2026-12-03, Thu)
+ vertical and horizontal `style = "elbow"` edges are drawn as two-point paths, so the arrowhead points at the target instead of taking its direction from a zero-length final segment (2026-12-03, Thu)

# ggtangle 0.1.6

+ `ggflow()` now shortens edge endpoints before drawing arrows so arrowheads do not overlap node symbols; `start_shave`, `end_shave` and `type_shave` control the offsets (2026-12-02, Wed)
+ merge `ggflow()` from the retired **ggflow** package: flow charts are now drawn from `from`/`to` edge lists via `igraph::graph_from_data_frame()`, `ggplot.igraph()` and `geom_edge()`; the tree-based `as.phylo()`/`ggtree()` implementation is dropped. `geom_scatter_rect` is imported from ggfun, not re-exported (2026-12-02, Wed)

# ggtangle 0.1.5

+ `cnetplot()` again accepts the legacy `categorySize = "pvalue"` style column name for
  plain gene-set lists. R partial-matched the argument onto `categorySizeBy`, so the
  "not supported" guard never fired and users instead saw "`categorySizeBy` must
  evaluate to a numeric vector"; missing values now raise an explanatory error.
  Fixes <https://github.com/YuLab-SMU/enrichplot/issues/346> (2026-11-04, Wed)

# ggtangle 0.1.4

+ `layout_cnet_category_rail()` provides a category-rail layout for tracing item-category
  relationships with less edge crossing.
+ `cnetplot(curvature = ...)` now uses a ggraph-compatible circular cubic
  Bezier arc layer supplied by `ggfun`, reproducing the former
  `geom_edge_arc()` radial control-point geometry (2026-10-04, Sun)
    - circular edges use endpoint-directed control points that contract toward
      the layout centre, preserving the original open-centre arc appearance
    - closes <https://github.com/YuLab-SMU/clusterProfiler/issues/799>

# ggtangle 0.1.3

+ `cnetplot()` supports `node_label_size` to control the size of the node label text (2026-09-22, Tue)
    - affects `enrichplot::cnetplot()` for `enrichResult`/`gseaResult`/`compareClusterResult`/(`mnseaResult`)
    - when `NULL` (default), the built-in label size is used
+ `mechgraph` object supports
+ `size_category=0` in `cnetplot` will disable the drawing of category nodes (2026-04-24, Fri)

# ggtangle 0.1.2

+ fix: handle node_label = "none" in cnet label layer (2026-04-22, Wed)
    - add an explicit "none" branch in ggplot_add.cnet_label()
    - avoid parsing "none" as a foldChange filter expression
    - fix compareCluster cnetplot when node_label is set to "none"

# ggtangle 0.1.1

+ `cnetplot()` supports `curvature` parameter to curve the edges (2026-01-16, Fri)
+ add `categorySizeBy` to control category node size in `cnetplot()` (2026-01-14, Wed)
    - `categorySizeBy` supports an expression (e.g., `itemNum`, `p.adjust`) or a formula (e.g., `~ -log10(p.adjust)`)
    - default is `~itemNum`
+ add `geom_edge_interactive()` and `geom_edge_text_interactive()` (2026-01-12, Mon)
+ support edge data with vertex names in `get_edge_plot_data()` to avoid ambiguity with non-unique labels (2026-01-12, Mon)
+ bug fixed in coloring edges of `cnetplot()` (2026-01-09, Fri)
    - <https://github.com/YuLab-SMU/enrichplot/issues/341>

# ggtangle 0.1.0

+ `geom_edge_text()` to add text labels for edges (2025-12-24, Wed)
+ add `layout_fishbone` (2025-12-24, Wed)
+ add more layouts (2025-12-01, Mon)
    - `layout_circular`
    - `layout_linear`
+ use 'quarto' as vignette builder (2025-12-01, Mon)

# ggtangle 0.0.9

+ add 'fc_threshold' to filter items by absolute fold change in `cnetplot()` (2025-11-30, Sun)

# ggtangle 0.0.8

+ disable `geom_point()` for item nodes in `cnetplot()` when `size_item=0` (2025-11-16, Thu)
+ use `linewidth` instead of `size` aesthetic for graph edge (2025-09-15, Mon)

# ggtangle 0.0.7

+ consistency with upcoming ggplot2 version (4.0.0) (2025-06-30, Mon)
+ add dependency on R >=4.1.0 as `|>` was used (2025-04-30, Wed)

# ggtangle 0.0.6

+ update DESCRIPTION to add citation (2024-12-17, Tue)
  - G Yu (2018) <doi:10.1093/molbev/msy194>
+ allow using layout name (e.g., 'nicely', 'kk') as in 'ggraph' (2024-12-13, Fri)

# ggtangle 0.0.5

+ allow `color_edge = "category"` to color edges based on the category information in `cnetplot()` (2024-11-29, Fri)
+ update `cnetplot()` to address issues (2024-11-15, Fri)
    - <https://github.com/YuLab-SMU/enrichplot/issues/293#issuecomment-2462502566>
+ update vignette to add a session of `cnetplot()` (2024-11-06, Wed)
+ 'node_label' can be a vector of selected items/genes to specify the items displayed in `cnetplot()` (2024-11-06, Wed)
    - if `options(cnetplot_subset = TRUE)`, all the edges and nodes of the genes that are not wanted to be labeled will be removed 
+ `geom_cnet_label()` allow detailed adjustment of `cnetplot()` labels (2024-11-06, Wed)
    - <https://github.com/YuLab-SMU/enrichplot/issues/194>
+ 'node_label' in `cnetplot()` supports new arguments (2024-11-05, Tue)
    - 'exclusive' to label genes that uniquely belong to categories
    - 'share' to label genes that are shared between categories
    - expression, like '> 1' or '< 1', to label those genes with `foldChange > 1` or `foldChange < 1`
    - <https://github.com/YuLab-SMU/enrichplot/issues/253>

# ggtangle 0.0.4

+ compatible with more igraph layouts (2024-10-29, Tue)

# ggtangle 0.0.3

+ `drag_network()` from 'enrichplot' (2024-10-24, Thu)
+ `cnetplot()` method for 'list' (2024-10-24, Thu)
+ re-export `ggfun::td_filter()` and `ggplot2::geom_point()`

# ggtangle 0.0.2

+ `geom_edge()` layer to draw network (2024-08-28, Wed) 
+ extend `ggplot()` to support 'igraph' object (2024-08-28, Wed) 
