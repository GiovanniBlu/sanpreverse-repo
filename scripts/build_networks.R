library(igraph)
library(stringr)

vault_dir <- "content"
out_dir   <- "content/plots"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

md_files <- list.files(vault_dir, pattern = "\\.md$", recursive = TRUE, full.names = TRUE)
md_files <- md_files[!grepl("(^|/)plots(/|$)", md_files)]

# Mappa nome nota (senza .md) -> cartella
node_names <- tools::file_path_sans_ext(basename(md_files))
node_group <- basename(dirname(md_files))

nodes_df <- unique(data.frame(
  name  = node_names,
  group = node_group,
  stringsAsFactors = FALSE
))

# Estrazione link [[...]]
edges_list <- lapply(seq_along(md_files), function(i) {
  txt <- paste(readLines(md_files[i], warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  raw_links <- str_match_all(txt, "\\[\\[([^\\]]+)\\]\\]")[[1]]
  if (nrow(raw_links) == 0) return(NULL)

  targets <- raw_links[, 2]
  targets <- str_split_fixed(targets, "\\|", 2)[, 1]
  targets <- str_split_fixed(targets, "#", 2)[, 1]
  targets <- str_trim(targets)
  targets <- targets[targets != ""]

  if (length(targets) == 0) return(NULL)

  data.frame(
    from = rep(node_names[i], length(targets)),
    to   = targets,
    stringsAsFactors = FALSE
  )
})

edges_df <- do.call(rbind, edges_list)
if (is.null(edges_df)) {
  edges_df <- data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)
}

# Assicura che anche le voci citate senza file .md esistano come nodi
missing_nodes <- setdiff(unique(c(edges_df$from, edges_df$to)), nodes_df$name)
if (length(missing_nodes) > 0) {
  nodes_df <- rbind(
    nodes_df,
    data.frame(name = missing_nodes, group = "Altro", stringsAsFactors = FALSE)
  )
}

g <- graph_from_data_frame(d = edges_df, vertices = nodes_df, directed = TRUE)
g <- simplify(g, remove.loops = TRUE, edge.attr.comb = "first")

# Palette scura/contrasto su sfondo bianco
groups <- sort(unique(V(g)$group))
pal <- setNames(grDevices::hcl.colors(length(groups), palette = "Dark 3"), groups)

# Slug sicuro per i nomi file
slugify <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^a-zA-Z0-9]+", "-", x))
  gsub("^-|-$", "", x)
}

# --- Funzione 1: Layout radiale (NPC, Luoghi, Gilde, Covauova) ---
plot_radial <- function(sg, center_name, out_file) {
  n <- vcount(sg)
  is_center <- V(sg)$name == center_name

  v_colors <- ifelse(is_center, "#D62828", pal[V(sg)$group])
  v_sizes  <- ifelse(is_center, 15, 9)
  v_frame  <- "#0F172A"

  coords <- matrix(0, nrow = n, ncol = 2)
  other_idx <- which(!is_center)

  if (length(other_idx) > 0) {
    # Ordina i vicini per cartella così i colori stanno vicini
    ord <- other_idx[order(V(sg)$group[other_idx], V(sg)$name[other_idx])]
    angles <- seq(pi / 2, pi / 2 - 2 * pi + (2 * pi / length(ord)), length.out = length(ord))
    coords[ord, 1] <- cos(angles)
    coords[ord, 2] <- sin(angles)
  }

  png(out_file, width = 1000, height = 780, res = 140)
  par(mar = c(1.5, 1.5, 3, 1.5), bg = "#FFFFFF")

  plot(
    sg,
    layout = coords,
    rescale = FALSE,
    xlim = c(-1.45, 1.45),
    ylim = c(-1.35, 1.35),
    vertex.color = v_colors,
    vertex.frame.color = v_frame,
    vertex.size = v_sizes,
    vertex.label = V(sg)$name,
    vertex.label.color = "#0F172A",
    vertex.label.cex = ifelse(is_center, 0.85, 0.68),
    vertex.label.dist = ifelse(is_center, 0, 1.35),
    edge.color = "#94A3B8",
    edge.arrow.size = 0.4,
    main = paste("Network:", center_name),
    col.main = "#0F172A",
    cex.main = 1.25
  )
  dev.off()
}

# --- Funzione 2: Schema a colonne per categoria (Sessioni o nodi molto densi) ---
plot_columns <- function(sg, center_name, out_file) {
  # Solo i nodi collegati (escluso il centro)
  other_names <- setdiff(V(sg)$name, center_name)
  other_groups <- V(sg)$group[match(other_names, V(sg)$name)]

  # Direzione rispetto al centro: out = citato dalla nota, in = cita la nota, both = entrambi
  out_targets <- neighbors(sg, center_name, mode = "out")$name
  in_sources  <- neighbors(sg, center_name, mode = "in")$name

  dir_type <- sapply(other_names, function(x) {
    is_out <- x %in% out_targets
    is_in  <- x %in% in_sources
    if (is_out && is_in) "both" else if (is_out) "out" else "in"
  })

  # Raggruppa per categoria
  cats <- sort(unique(other_groups))
  n_cats <- max(length(cats), 1)
  max_items <- max(table(other_groups))
  fig_h <- max(680, 180 + max_items * 52)

  png(out_file, width = 1150, height = fig_h, res = 140)
  par(mar = c(1.5, 1, 3.2, 1), bg = "#FFFFFF")

  plot.new()
  plot.window(xlim = c(0.4, n_cats + 0.6), ylim = c(0, max_items + 1.6))
  title(main = paste("Network:", center_name), col.main = "#0F172A", cex.main = 1.25)

  for (ci in seq_along(cats)) {
    cat_name <- cats[ci]
    items <- sort(other_names[other_groups == cat_name])
    cat_col <- pal[cat_name]

    # Intestazione colonna
    text(x = ci, y = max_items + 1.1, labels = cat_name, font = 2, cex = 0.8, col = cat_col)
    segments(x0 = ci - 0.35, y0 = max_items + 0.85, x1 = ci + 0.35, y1 = max_items + 0.85, col = cat_col, lwd = 2)

    for (ri in seq_along(items)) {
      item_name <- items[ri]
      y_pos <- max_items - ri + 0.4
      dt <- dir_type[item_name]

      # Pallina colorata: bordo pieno per link reciproco/uscente, cerchio chiaro per solo entrante
      bg_col <- if (dt == "in") "#FFFFFF" else cat_col
      points(x = ci - 0.32, y = y_pos, pch = 21, bg = bg_col, col = "#0F172A", cex = 1.15, lwd = 1.2)
      text(x = ci - 0.25, y = y_pos, labels = item_name, adj = c(0, 0.5), cex = 0.68, col = "#0F172A")
    }
  }

  # Piccola legenda in basso
  legend(
    "bottom",
    horiz = TRUE,
    bty = "n",
    pch = c(21, 21),
    pt.bg = c("#475569", "#FFFFFF"),
    col = c("#0F172A", "#0F172A"),
    legend = c("Citato nella nota (o reciproco)", "Cita questa nota"),
    cex = 0.65,
    text.col = "#334155",
    inset = -0.02,
    xpd = TRUE
  )
  dev.off()
}

# Genera un PNG per ogni nota del vault
for (v in node_names) {
  if (!(v %in% V(g)$name)) next

  sub_ids <- ego(g, order = 1, nodes = v, mode = "all")[[1]]
  sg <- induced_subgraph(g, vids = sub_ids)
  out_file <- file.path(out_dir, paste0(slugify(v), ".png"))

  v_group <- V(g)$group[match(v, V(g)$name)]
  n_neighbors <- vcount(sg) - 1

  if (n_neighbors == 0) {
    # Nota isolata: piccolo grafico pulito
    png(out_file, width = 800, height = 300, res = 140)
    par(mar = c(1, 1, 2.5, 1), bg = "#FFFFFF")
    plot.new()
    title(main = paste("Network:", v), col.main = "#0F172A", cex.main = 1.2)
    text(0.5, 0.5, "Nessun collegamento diretto trovato", col = "#64748B", cex = 0.85)
    dev.off()
  } else if (v_group == "Sessioni" || n_neighbors > 14) {
    plot_columns(sg, v, out_file)
  } else {
    plot_radial(sg, v, out_file)
  }
}

cat("PNG generati in", out_dir, ":", length(list.files(out_dir, pattern = "\\.png$")), "\n")
