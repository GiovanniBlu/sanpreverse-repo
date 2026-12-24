library(stringr)

content_dir <- "content"
plots_rel   <- "plots"

slugify <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^a-zA-Z0-9]+", "-", x))
  gsub("^-|-$", "", x)
}

md_files <- list.files(content_dir, pattern = "\\.md$", recursive = TRUE, full.names = TRUE)
marker_start <- "<!-- R-NETWORK-PLOT:START -->"

for (f in md_files) {
  txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (str_detect(txt, fixed(marker_start))) next
  
  voce <- tools::file_path_sans_ext(basename(f))
  img_path <- file.path(plots_rel, paste0(slugify(voce), ".png"))
  plot_file <- file.path(content_dir, img_path)
  if (!file.exists(plot_file)) next
  
  # Percorso relativo dalla cartella della nota a content/plots/
  rel_depth <- length(strsplit(dirname(substr(f, nchar(content_dir) + 2, nchar(f))), "/")[[1]])
  prefix <- if (dirname(f) == content_dir) "" else paste(rep("../", rel_depth), collapse = "")
  md_img <- paste0(
    "\n\n", marker_start, "\n",
    "## Network della voce\n",
    "![Network ", voce, "](", prefix, img_path, ")\n",
    "<!-- R-NETWORK-PLOT:END -->\n"
  )
  
  writeLines(paste0(txt, md_img), f, useBytes = TRUE)
}

cat("PNG trovati in content/plots:", length(list.files("content/plots", pattern = "\\.png$")), "\n")
cat("Primi file PNG:", paste(head(list.files("content/plots", pattern = "\\.png$"), 5), collapse = ", "), "\n")
