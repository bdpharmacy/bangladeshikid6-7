# Create Welch p-value heatmaps for cortical, subcortical, hippocampal, and amygdala data.
# Open this file in RStudio and run it from top to bottom.
# The script uses only base R, so no extra package installation is required.

input_file <- "C:/Users/badal/Desktop/Project/004_Bangladeshi_Child/03_International Journal of Developmental Neuroscience/2_Revision/kids_brain_20260623.xlsx"
output_dir <- "C:/Users/badal/Documents/Codex/2026-06-23/a-key-methodological-issue-concerns-the/outputs"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

etiv_scale <- 100000

xml_unescape <- function(x) {
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  x
}

get_attr <- function(tag, attr) {
  m <- regexec(paste0(attr, "=\"([^\"]*)\""), tag, perl = TRUE)
  hit <- regmatches(tag, m)[[1]]
  if (length(hit) >= 2) hit[2] else NA_character_
}

excel_col_number <- function(x) {
  letters <- strsplit(x, "", fixed = TRUE)[[1]]
  sum((match(letters, LETTERS)) * 26 ^ rev(seq_along(letters) - 1))
}

extract_text_nodes <- function(xml_fragment) {
  tags <- regmatches(xml_fragment, gregexpr("<t[^>]*>.*?</t>", xml_fragment, perl = TRUE))[[1]]
  if (length(tags) == 0 || identical(tags, character(0))) return("")
  text <- gsub("<t[^>]*>|</t>", "", tags, perl = TRUE)
  xml_unescape(paste(text, collapse = ""))
}

read_shared_strings <- function(xlsx_dir) {
  ss_path <- file.path(xlsx_dir, "xl", "sharedStrings.xml")
  if (!file.exists(ss_path)) return(character(0))
  xml <- paste(readLines(ss_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  si_tags <- regmatches(xml, gregexpr("<si>.*?</si>", xml, perl = TRUE))[[1]]
  if (length(si_tags) == 0 || identical(si_tags, character(0))) return(character(0))
  vapply(si_tags, extract_text_nodes, character(1))
}

workbook_sheet_map <- function(xlsx_dir) {
  wb_path <- file.path(xlsx_dir, "xl", "workbook.xml")
  rel_path <- file.path(xlsx_dir, "xl", "_rels", "workbook.xml.rels")
  wb <- paste(readLines(wb_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  rels <- paste(readLines(rel_path, warn = FALSE, encoding = "UTF-8"), collapse = "")

  sheet_tags <- regmatches(wb, gregexpr("<sheet\\s[^>]+>", wb, perl = TRUE))[[1]]
  rel_tags <- regmatches(rels, gregexpr("<Relationship\\s[^>]+>", rels, perl = TRUE))[[1]]

  rel_ids <- vapply(rel_tags, get_attr, character(1), attr = "Id")
  rel_targets <- vapply(rel_tags, get_attr, character(1), attr = "Target")
  names(rel_targets) <- rel_ids

  sheet_names <- xml_unescape(vapply(sheet_tags, get_attr, character(1), attr = "name"))
  sheet_ids <- vapply(sheet_tags, get_attr, character(1), attr = "r:id")
  targets <- rel_targets[sheet_ids]
  targets <- ifelse(grepl("^/", targets), sub("^/", "", targets), file.path("xl", targets))
  data.frame(name = sheet_names, target = targets, stringsAsFactors = FALSE)
}

read_xlsx_sheet_base <- function(path, sheet_name) {
  xlsx_dir <- tempfile("xlsx_unzip_")
  dir.create(xlsx_dir)
  on.exit(unlink(xlsx_dir, recursive = TRUE), add = TRUE)
  unzip(path, exdir = xlsx_dir)

  sheets <- workbook_sheet_map(xlsx_dir)
  sheet_row <- sheets[tolower(sheets$name) == tolower(sheet_name), , drop = FALSE]
  if (nrow(sheet_row) == 0) {
    stop("Worksheet not found: ", sheet_name, ". Available sheets: ", paste(sheets$name, collapse = ", "))
  }

  shared <- read_shared_strings(xlsx_dir)
  sheet_path <- file.path(xlsx_dir, sheet_row$target[1])
  xml <- paste(readLines(sheet_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  cell_tags <- regmatches(xml, gregexpr("<c[^>]*(?:/>|>.*?</c>)", xml, perl = TRUE))[[1]]

  cells <- list()
  max_row <- 0
  max_col <- 0
  for (tag in cell_tags) {
    ref <- get_attr(tag, "r")
    if (is.na(ref)) next
    col_letters <- gsub("[0-9]", "", ref)
    row_number <- as.integer(gsub("[A-Z]", "", ref))
    col_number <- excel_col_number(col_letters)
    max_row <- max(max_row, row_number)
    max_col <- max(max_col, col_number)

    cell_type <- get_attr(tag, "t")
    v_match <- regexec("<v[^>]*>(.*?)</v>", tag, perl = TRUE)
    v_hit <- regmatches(tag, v_match)[[1]]
    value <- if (length(v_hit) >= 2) v_hit[2] else ""

    if (!is.na(cell_type) && cell_type == "s") {
      value <- shared[as.integer(value) + 1]
    } else if (!is.na(cell_type) && cell_type == "inlineStr") {
      value <- extract_text_nodes(tag)
    } else {
      value <- xml_unescape(value)
    }
    cells[[length(cells) + 1]] <- list(row = row_number, col = col_number, value = value)
  }

  mat <- matrix(NA_character_, nrow = max_row, ncol = max_col)
  for (cell in cells) mat[cell$row, cell$col] <- cell$value
  header <- mat[1, ]
  header[is.na(header) | header == ""] <- paste0("X", which(is.na(header) | header == ""))
  dat <- as.data.frame(mat[-1, , drop = FALSE], stringsAsFactors = FALSE)
  names(dat) <- make.unique(header)
  dat[rowSums(!is.na(dat) & dat != "") > 0, , drop = FALSE]
}

find_sheet_name <- function(possible_names) {
  xlsx_dir <- tempfile("xlsx_unzip_")
  dir.create(xlsx_dir)
  on.exit(unlink(xlsx_dir, recursive = TRUE), add = TRUE)
  unzip(input_file, exdir = xlsx_dir)
  sheets <- workbook_sheet_map(xlsx_dir)$name
  hit <- sheets[tolower(sheets) %in% tolower(possible_names)]
  if (length(hit) == 0) {
    stop("None of these sheets were found: ", paste(possible_names, collapse = ", "))
  }
  hit[1]
}

as_num <- function(x) suppressWarnings(as.numeric(x))

group_masks <- function(sex_values) {
  sex_chr <- trimws(as.character(sex_values))
  sex_num <- suppressWarnings(as.numeric(sex_chr))
  list(
    boys = sex_chr %in% c("Boys", "boys", "Male", "male", "M", "m") | sex_num == 2,
    girls = sex_chr %in% c("Girls", "girls", "Female", "female", "F", "f") | sex_num == 1
  )
}

safe_welch_p <- function(x, y) {
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  if (length(x) < 2 || length(y) < 2) return(NA_real_)
  out <- try(t.test(x, y, var.equal = FALSE)$p.value, silent = TRUE)
  if (inherits(out, "try-error")) NA_real_ else out
}

pct_diff <- function(boys, girls) {
  b <- mean(boys, na.rm = TRUE)
  g <- mean(girls, na.rm = TRUE)
  (b - g) / g * 100
}

format_p <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.0001) return("<0.0001")
  if (p < 0.01) return(sub("\\.?0+$", "", sprintf("%.4f", p)))
  if (p < 0.1) return(sub("\\.?0+$", "", sprintf("%.3f", p)))
  signif(p, 3)
}

format_pct <- function(x) {
  if (is.na(x)) "" else sprintf("%.1f", x)
}

p_fill <- function(p) {
  if (is.na(p)) return("#FFFFFF")
  if (p < 0.001) "#006D2C" else if (p < 0.01) "#31A354" else if (p < 0.05) "#74C476" else if (p < 0.10) "#C7E9C0" else "#F2F2F2"
}

p_text_col <- function(p) {
  if (!is.na(p) && p < 0.01) "#FFFFFF" else "#111111"
}

pct_fill <- function(x) {
  if (is.na(x)) return("#FFFFFF")
  if (x <= -20) "#7F0000" else if (x <= -10) "#E34A33" else if (x <= -5) "#FDBB84" else if (x < -1) "#FEE8C8" else if (x < 2) "#F7FBFF" else if (x < 5) "#C6DBEF" else if (x < 10) "#6BAED6" else if (x < 20) "#3182BD" else "#08306B"
}

pct_text_col <- function(x) {
  if (!is.na(x) && (x <= -10 || x >= 10)) "#FFFFFF" else "#111111"
}

analyze_sheet <- function(sheet_name, title, region_cols = NULL, sort_by = "raw_p") {
  dat <- read_xlsx_sheet_base(input_file, sheet_name)
  sex_col <- names(dat)[grepl("^Sex", names(dat), ignore.case = TRUE)][1]
  etiv_col <- names(dat)[tolower(trimws(names(dat))) == "etiv"][1]
  if (is.na(sex_col) || is.na(etiv_col)) stop("Missing Sex or eTIV column in ", sheet_name)

  if (is.null(region_cols)) {
    exclude <- c("subjid", "subjid.1", tolower(sex_col), tolower(etiv_col))
    region_cols <- names(dat)[!(tolower(names(dat)) %in% exclude)]
  }
  region_cols <- region_cols[region_cols %in% names(dat)]
  region_cols <- region_cols[vapply(region_cols, function(region) {
    any(is.finite(as_num(dat[[region]])))
  }, logical(1))]

  masks <- group_masks(dat[[sex_col]])
  etiv <- as_num(dat[[etiv_col]])

  rows <- lapply(region_cols, function(region) {
    raw <- as_num(dat[[region]])
    normalized <- raw / etiv * etiv_scale

    raw_boys <- raw[masks$boys]
    raw_girls <- raw[masks$girls]
    norm_boys <- normalized[masks$boys]
    norm_girls <- normalized[masks$girls]

    data.frame(
      group = title,
      region = region,
      boys_n_raw = sum(is.finite(raw_boys)),
      girls_n_raw = sum(is.finite(raw_girls)),
      raw_p = safe_welch_p(raw_boys, raw_girls),
      raw_pct_diff = pct_diff(raw_boys, raw_girls),
      etiv_p = safe_welch_p(norm_boys, norm_girls),
      etiv_pct_diff = pct_diff(norm_boys, norm_girls),
      stringsAsFactors = FALSE
    )
  })
  res <- do.call(rbind, rows)
  if (sort_by == "etiv_p") {
    res <- res[order(res$etiv_p, res$raw_p, res$region), ]
  } else {
    res <- res[order(res$raw_p, res$etiv_p, res$region), ]
  }
  rownames(res) <- NULL
  res
}

draw_heatmap <- function(res, title, file_base) {
  n <- nrow(res)
  height_in <- max(4.6, 1.6 + n * 0.185)
  width_in <- 8.3
  draw_one <- function(device_fun, file, ...) {
    device_fun(file, width = width_in, height = height_in, units = "in", res = 300, ...)
    on.exit(dev.off(), add = TRUE)
    par(mar = c(0, 0, 0, 0), xpd = NA, family = "sans")
    plot.new()
    plot.window(xlim = c(0, 8.3), ylim = c(0, n + 6.0), xaxs = "i", yaxs = "i")

    label_x0 <- 0.15
    label_x1 <- 3.35
    cell_w <- 1.10
    cell_x <- label_x1 + (0:3) * cell_w
    row_h <- 0.82
    title_y0 <- n + 4.60
    title_y1 <- n + 5.15
    group_y <- n + 4.05
    header_y <- n + 3.55
    first_row_y <- n + 2.65
    row_cex <- if (n >= 32) 0.63 else if (n >= 22) 0.72 else 0.86

    rect(label_x0, title_y0, label_x1 + 4 * cell_w, title_y1, col = "#000000", border = "#000000")
    text((label_x0 + label_x1 + 4 * cell_w) / 2, (title_y0 + title_y1) / 2, title, col = "#FFFFFF", font = 2, cex = 1.02)

    text(label_x1 + cell_w, group_y, "Non-normalized", font = 2, cex = 0.82, col = "#444444")
    text(label_x1 + 3 * cell_w, group_y, "eTIV-normalized", font = 2, cex = 0.82, col = "#444444")
    for (i in seq_along(cell_x)) {
      text(cell_x[i] + cell_w / 2, header_y, c("p value", "% diff", "p value", "% diff")[i], font = 2, cex = 0.80, col = "#444444")
    }

    for (i in seq_len(n)) {
      y <- first_row_y - (i - 1) * row_h
      text(label_x1 - 0.08, y, res$region[i], adj = 1, cex = row_cex, col = "#333333")
      values <- list(
        list(value = res$raw_p[i], label = format_p(res$raw_p[i]), fill = p_fill(res$raw_p[i]), txt = p_text_col(res$raw_p[i])),
        list(value = res$raw_pct_diff[i], label = format_pct(res$raw_pct_diff[i]), fill = pct_fill(res$raw_pct_diff[i]), txt = pct_text_col(res$raw_pct_diff[i])),
        list(value = res$etiv_p[i], label = format_p(res$etiv_p[i]), fill = p_fill(res$etiv_p[i]), txt = p_text_col(res$etiv_p[i])),
        list(value = res$etiv_pct_diff[i], label = format_pct(res$etiv_pct_diff[i]), fill = pct_fill(res$etiv_pct_diff[i]), txt = pct_text_col(res$etiv_pct_diff[i]))
      )
      for (j in seq_along(values)) {
        rect(cell_x[j], y - row_h / 2, cell_x[j] + cell_w, y + row_h / 2, col = values[[j]]$fill, border = "#FFFFFF")
        text(cell_x[j] + cell_w / 2, y, values[[j]]$label, cex = row_cex, col = values[[j]]$txt)
      }
    }

    legend_y <- 0.88
    text(label_x0, legend_y + 0.35, "p value: darker green = smaller p; % diff: blue = boys higher, orange/red = boys lower.", adj = 0, cex = 0.72, col = "#333333")
    text(label_x0, legend_y - 0.05, "% diff = (boys mean - girls mean) / girls mean x 100. eTIV-normalized = regional value / eTIV.", adj = 0, cex = 0.72, col = "#333333")
  }

  png_file <- file.path(output_dir, paste0(file_base, ".png"))
  tif_file <- file.path(output_dir, paste0(file_base, ".tif"))
  draw_one(png, png_file, type = "cairo")
  draw_one(tiff, tif_file, compression = "lzw")
  invisible(c(png = png_file, tif = tif_file))
}

sheet_aparc <- find_sheet_name(c("aparc"))
sheet_aseg <- find_sheet_name(c("aseg"))
sheet_hippo <- find_sheet_name(c("hippo", "hippocampus"))
sheet_amyg <- find_sheet_name(c("amyg", "amygdala"))

hippo_regions <- c("CA1", "CA3", "CA4", "Fimbria", "Fissure", "GC-ML_DG", "HATA", "Molecular_layer", "Parasubiculum", "Presubiculum", "Subiculum", "Tail")
amyg_regions <- c("Acc.-Basal-N", "Anterior-amyg", "Basal-N", "Central-N", "Cortical-N", "CorticoamygT", "Lateral-N", "Medial-N", "Paralaminar-N")

results <- list(
  cortical = analyze_sheet(sheet_aparc, "Cortical regions"),
  subcortical = analyze_sheet(sheet_aseg, "Subcortical regions"),
  hippocampal = analyze_sheet(sheet_hippo, "Hippocampal subfields", region_cols = hippo_regions),
  amygdala = analyze_sheet(sheet_amyg, "Amygdala subfields", region_cols = amyg_regions)
)

output_files <- list(
  cortical = draw_heatmap(results$cortical, "Cortical regions", "welch_heatmap_aparc_cortical"),
  subcortical = draw_heatmap(results$subcortical, "Subcortical regions", "welch_heatmap_aseg_subcortical"),
  hippocampal = draw_heatmap(results$hippocampal, "Hippocampal subfields", "welch_heatmap_hippo_hippocampal"),
  amygdala = draw_heatmap(results$amygdala, "Amygdala subfields", "welch_heatmap_amyg_amygdala")
)

results_table <- do.call(rbind, results)
write.csv(results_table, file.path(output_dir, "welch_heatmap_results.csv"), row.names = FALSE)

print(output_files)
print(file.path(output_dir, "welch_heatmap_results.csv"))
