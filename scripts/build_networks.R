library(igraph)
library(stringr)

vault_dir <- "content"
out_dir   <- "content/plots"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

md_files <- list.files(vault_dir, pattern = "\\.md$", recursive = TRUE, full.names = TRUE)
# Esclude eventuali note in plots/
md_files <- md_files[!grepl("(^|/)plots(/|$)", md_files)]

# Mappa nome nota (senza .md) -> cartella (per colorare i nodi per categoria)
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

# Assicura che anche le voci citate ma senza file .md esistano come nodi
missing_nodes <- setdiff(unique(c(edges_df$from, edges_df$to)), nodes_df$name)
if (length(missing_nodes) > 0) {
  nodes_df <- rbind(
    nodes_df,
    data.frame(name = missing_nodes, group = "Missing", stringsAsFactors = FALSE)
  )
}

g <- graph_from_data_frame(d = edges_df, vertices = nodes_df, directed = TRUE)
g <- simplify(g, remove.loops = TRUE, edge.attr.comb = "first")

# Palette per cartella
groups <- unique(V(g)$group)
pal <- setNames(grDevices::hcl.colors(length(groups), palette = "Dynamic"), groups)

# Slug sicuro per i nomi file
slugify <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^a-zA-Z0-9]+", "-", x))
  gsub("^-|-$", "", x)
}

# Un plot per ciascuna voce esistente nel vault
for (v in node_names) {
  if (!(v %in% V(g)$name)) next

  sub_ids <- ego(g, order = 1, nodes = v, mode = "all")[[1]]
  sg <- induced_subgraph(g, vids = sub_ids)

  is_center <- V(sg)$name == v
  v_colors  <- ifelse(is_center, "#E63946", pal[V(sg)$group])
  v_sizes   <- ifelse(is_center, 16, 9)
  v_frame   <- ifelse(is_center, "#1D3557", "#FFFFFF")

  out_file <- file.path(out_dir, paste0(slugify(v), ".png"))
  png(out_file, width = 1000, height = 750, res = 140)
  par(mar = c(1, 1, 3, 1), bg = "#0F172A")

  set.seed(42)
  lay <- layout_with_fr(sg)

  plot(
    sg,
    layout = lay,
    vertex.color = v_colors,
    vertex.frame.color = v_frame,
    vertex.size = v_sizes,
    vertex.label = V(sg)$name,
    vertex.label.color = "#F8FAFC",
    vertex.label.cex = ifelse(is_center, 0.8, 0.65),
    vertex.label.dist = 1.2,
    edge.color = "#94A3B8",
    edge.arrow.size = 0.45,
    main = paste("Network:", v),
    col.main = "#F8FAFC",
    cex.main = 1.3
  )
  dev.off()
}
