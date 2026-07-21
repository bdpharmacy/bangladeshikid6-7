# Publication-style cerebellum heatmap.
# Open this file in RStudio and run it from top to bottom.
# The analysis uses Welch p values, but the visible figure labels show only "p value".

input_file <- "C:/Users/badal/Desktop/Project/004_Bangladeshi_Child/03_International Journal of Developmental Neuroscience/2_Revision/kids_brain_20260623.xlsx"
output_dir <- "C:/Users/badal/Documents/Codex/2026-06-23/a-key-methodological-issue-concerns-the/outputs"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

worksheet_name <- "cerebellum"
etiv_scale <- 100000

copy_workbook_for_reading <- function(path) {
  tmp <- tempfile(fileext = ".xlsx")
  copied <- suppressWarnings(file.copy(path, tmp, overwrite = TRUE))
  if (!isTRUE(copied)) {
    src <- normalizePath(path, winslash = "\\", mustWork = TRUE)
    dst <- normalizePath(tmp, winslash = "\\", mustWork = FALSE)
    ps <- paste0(
      "$src = '", gsub("'", "''", src), "'; ",
      "$dst = '", gsub("'", "''", dst), "'; ",
      "$in = [System.IO.File]::Open($src, [System.IO.FileMode]::Open, ",
      "[System.IO.FileAccess]::Read, [System.IO.FileShare]::ReadWrite); ",
      "$out = [System.IO.File]::Open($dst, [System.IO.FileMode]::Create, ",
      "[System.IO.FileAccess]::Write, [System.IO.FileShare]::None); ",
      "try { $in.CopyTo($out) } finally { $out.Dispose(); $in.Dispose() }"
    )
    status <- system2(
      "powershell",
      c("-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", ps),
      stdout = FALSE,
      stderr = FALSE
    )
    if (!identical(status, 0L) || !file.exists(tmp)) {
      stop("Could not create a readable copy of the workbook. ",
           "If Excel has it open, please save it and try again.")
    }
  }
  tmp
}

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
  readable_file <- copy_workbook_for_reading(path)
  on.exit(unlink(readable_file), add = TRUE)

  xlsx_dir <- tempfile("xlsx_unzip_")
  dir.create(xlsx_dir)
  on.exit(unlink(xlsx_dir, recursive = TRUE), add = TRUE)
  unzip(readable_file, exdir = xlsx_dir)

  sheets <- workbook_sheet_map(xlsx_dir)
  sheet_row <- sheets[tolower(sheets$name) == tolower(sheet_name), , drop = FALSE]
  if (nrow(sheet_row) == 0) {
    stop("Worksheet not found: ", sheet_name,
         ". Available sheets: ", paste(sheets$name, collapse = ", "))
  }

  shared <- read_shared_strings(xlsx_dir)
  sheet_path <- file.path(xlsx_dir, sheet_row$target[1])
  sheet_xml <- paste(readLines(sheet_path, warn = FALSE, encoding = "UTF-8"), collapse = "")
  row_tags <- regmatches(sheet_xml, gregexpr("<row[^>]*>.*?</row>", sheet_xml, perl = TRUE))[[1]]
  if (length(row_tags) == 0 || identical(row_tags, character(0))) stop("No rows found in worksheet: ", sheet_name)

  parsed_rows <- lapply(row_tags, function(row_xml) {
    cell_tags <- regmatches(row_xml, gregexpr("<c[^>]*>.*?</c>", row_xml, perl = TRUE))[[1]]
    if (length(cell_tags) == 0 || identical(cell_tags, character(0))) return(character(0))
    vals <- character(0)
    for (cell in cell_tags) {
      ref <- get_attr(sub("^(<c[^>]*>).*$", "\\1", cell), "r")
      col <- gsub("[0-9]", "", ref)
      idx <- excel_col_number(col)
      type <- get_attr(sub("^(<c[^>]*>).*$", "\\1", cell), "t")
      value <- ""
      if (grepl("<v>", cell, fixed = TRUE)) {
        value <- sub(".*<v>(.*?)</v>.*", "\\1", cell, perl = TRUE)
        if (identical(type, "s")) value <- shared[as.integer(value) + 1]
      } else if (grepl("<is>", cell, fixed = TRUE)) {
        value <- extract_text_nodes(cell)
      }
      vals[idx] <- xml_unescape(value)
    }
    vals
  })

  max_cols <- max(vapply(parsed_rows, length, integer(1)))
  mat <- do.call(rbind, lapply(parsed_rows, function(x) {
    length(x) <- max_cols
    x
  }))
  headers <- make.names(mat[1, ], unique = TRUE)
  out <- as.data.frame(mat[-1, , drop = FALSE], stringsAsFactors = FALSE)
  names(out) <- headers
  out
}

as_num <- function(x) suppressWarnings(as.numeric(x))

group_to_masks <- function(group_vector) {
  g <- trimws(as.character(group_vector))
  numeric_g <- suppressWarnings(as.numeric(g))
  boys <- (!is.na(numeric_g) & numeric_g == 2) |
    grepl("^boy|^male|^m$", g, ignore.case = TRUE)
  girls <- (!is.na(numeric_g) & numeric_g == 1) |
    grepl("^girl|^female|^f$", g, ignore.case = TRUE)
  list(boys = boys, girls = girls)
}

pct_difference <- function(boys_values, girls_values) {
  boys_mean <- mean(boys_values, na.rm = TRUE)
  girls_mean <- mean(girls_values, na.rm = TRUE)
  if (is.na(girls_mean) || girls_mean == 0) return(NA_real_)
  (boys_mean - girls_mean) / girls_mean * 100
}

welch_p <- function(boys_values, girls_values) {
  boys_values <- boys_values[is.finite(boys_values)]
  girls_values <- girls_values[is.finite(girls_values)]
  if (length(boys_values) < 2 || length(girls_values) < 2) return(NA_real_)
  tryCatch(t.test(boys_values, girls_values, var.equal = FALSE)$p.value,
           error = function(e) NA_real_)
}

parse_cerebellum_region <- function(region) {
  region <- trimws(region)
  side <- if (grepl("\\s+total$", region, ignore.case = TRUE)) {
    "Total"
  } else if (grepl("\\s+right$", region, ignore.case = TRUE)) {
    "Right"
  } else if (grepl("\\s+left$", region, ignore.case = TRUE)) {
    "Left"
  } else {
    "Other"
  }
  base <- sub("\\s+(total|right|left)$", "", region, ignore.case = TRUE)
  data.frame(panel = side, region = base, stringsAsFactors = FALSE)
}

compute_cerebellum_results <- function(data) {
  group <- data[[2]]
  etiv <- as_num(data[[3]])
  masks <- group_to_masks(group)
  measure_cols <- names(data)[4:ncol(data)]
  display_names <- trimws(gsub("\\.+", " ", measure_cols))
  display_names <- gsub("\\s+", " ", display_names)
  display_names <- sub("^Cerebellum total$", "Cerebellum total", display_names)

  rows <- lapply(seq_along(measure_cols), function(i) {
    values <- as_num(data[[measure_cols[i]]])
    normalized <- values / etiv * etiv_scale
    parsed <- parse_cerebellum_region(display_names[i])
    data.frame(
      group = "Cerebellar regions",
      panel = parsed$panel,
      region = parsed$region,
      boys_n_raw = sum(masks$boys & is.finite(values)),
      girls_n_raw = sum(masks$girls & is.finite(values)),
      raw_p = welch_p(values[masks$boys], values[masks$girls]),
      raw_pct_diff = pct_difference(values[masks$boys], values[masks$girls]),
      boys_n_etiv = sum(masks$boys & is.finite(normalized)),
      girls_n_etiv = sum(masks$girls & is.finite(normalized)),
      etiv_p = welch_p(normalized[masks$boys], normalized[masks$girls]),
      etiv_pct_diff = pct_difference(normalized[masks$boys], normalized[masks$girls]),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)

  panel_order <- c("Total", "Right", "Left")
  region_order <- unique(out$region[out$panel == "Total"])
  out$panel <- factor(out$panel, levels = panel_order)
  out$region <- factor(out$region, levels = region_order)
  out <- out[order(out$panel, out$region), ]
  out$panel <- as.character(out$panel)
  out$region <- as.character(out$region)
  out
}

format_p <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.0001) return("<0.0001")
  if (p < 0.01) return(sub("\\.?0+$", "", sprintf("%.4f", p)))
  if (p < 0.1) return(sub("\\.?0+$", "", sprintf("%.3f", p)))
  as.character(signif(p, 3))
}

format_pct <- function(x) {
  if (is.na(x)) "" else sprintf("%.1f", x)
}

p_fill <- function(p) {
  if (is.na(p)) return("#FFFFFF")
  if (p < 0.001) {
    "#006D2C"
  } else if (p < 0.01) {
    "#31A354"
  } else if (p < 0.05) {
    "#74C476"
  } else if (p < 0.10) {
    "#C7E9C0"
  } else {
    "#F2F2F2"
  }
}

p_text_col <- function(p) {
  if (!is.na(p) && p < 0.001) "#FFFFFF" else "#1A1A1A"
}

pct_fill <- function(x) {
  if (is.na(x)) return("#FFFFFF")
  if (x <= -20) {
    "#7F0000"
  } else if (x <= -10) {
    "#E34A33"
  } else if (x <= -5) {
    "#FDBB84"
  } else if (x < -1) {
    "#FEE8C8"
  } else if (x < 2) {
    "#F7FBFF"
  } else if (x < 5) {
    "#C6DBEF"
  } else if (x < 10) {
    "#6BAED6"
  } else if (x < 20) {
    "#3182BD"
  } else {
    "#08306B"
  }
}

pct_text_col <- function(x) {
  if (!is.na(x) && (x <= -10 || x >= 10)) "#FFFFFF" else "#1A1A1A"
}

fit_cex <- function(label, max_width, cex = 0.56, min_cex = 0.36, font = 1) {
  cex_use <- cex
  while (strwidth(label, cex = cex_use, font = font) > max_width &&
         cex_use > min_cex) {
    cex_use <- cex_use - 0.01
  }
  cex_use
}

draw_right_text <- function(label, x, y, max_width, cex = 0.56,
                            min_cex = 0.38, font = 1, col = "#252525") {
  text(x, y, label, cex = fit_cex(label, max_width, cex, min_cex, font),
       font = font, col = col, adj = c(1, 0.5))
}

draw_center_text <- function(label, x, y, max_width, cex = 0.50,
                             min_cex = 0.36, font = 1, col = "#252525") {
  text(x, y, label, cex = fit_cex(label, max_width, cex, min_cex, font),
       font = font, col = col, adj = c(0.5, 0.5))
}

draw_legend <- function(x, y, title, labels, fills, box_w = 0.24) {
  text(x, y + 0.24, title, adj = c(0, 0.5), cex = 0.58,
       font = 2, col = "#222222")
  for (i in seq_along(fills)) {
    x0 <- x + (i - 1) * (box_w + 0.035)
    rect(x0, y + 0.04, x0 + box_w, y + 0.18,
         col = fills[i], border = "#FFFFFF", lwd = 0.5)
    text(x0 + box_w / 2, y - 0.03, labels[i], cex = 0.38,
         adj = c(0.5, 0.5), col = "#333333")
  }
}

draw_panel <- function(dat, x0, x1, panel_label, panel_title,
                       title_y, group_y, header_y, data_top, row_h) {
  label_w <- 1.22
  label_right <- x0 + label_w
  cell_start <- label_right + 0.06
  cell_gap <- 0.014
  block_gap <- 0.07
  cell_w <- (x1 - cell_start - block_gap - 3 * cell_gap) / 4
  cell_x <- c(
    cell_start,
    cell_start + cell_w + cell_gap,
    cell_start + 2 * (cell_w + cell_gap) + block_gap,
    cell_start + 3 * (cell_w + cell_gap) + block_gap
  )

  text(x0, title_y, panel_label, adj = c(0, 0.5), cex = 1.08,
       font = 2, col = "#111111")
  text(x0 + 0.28, title_y, panel_title, adj = c(0, 0.5), cex = 0.72,
       font = 2, col = "#111111")
  segments(x0, title_y - 0.20, x1, title_y - 0.20,
           col = "#5A5A5A", lwd = 0.75)

  rect(cell_x[1], group_y - 0.12, cell_x[2] + cell_w, group_y + 0.12,
       col = "#EFEFEF", border = NA)
  rect(cell_x[3], group_y - 0.12, cell_x[4] + cell_w, group_y + 0.12,
       col = "#EFEFEF", border = NA)
  text(mean(c(cell_x[1], cell_x[2] + cell_w)), group_y, "Non-normalized",
       cex = 0.47, font = 2, col = "#333333")
  text(mean(c(cell_x[3], cell_x[4] + cell_w)), group_y, "eTIV-normalized",
       cex = 0.47, font = 2, col = "#333333")

  headers <- c("p value", "% diff", "p value", "% diff")
  for (j in seq_along(headers)) {
    text(cell_x[j] + cell_w / 2, header_y, headers[j],
         cex = 0.44, font = 2, col = "#555555")
  }

  for (i in seq_len(nrow(dat))) {
    y_mid <- data_top - (i - 0.5) * row_h
    if (i %% 2 == 0) {
      rect(x0, y_mid - row_h / 2, x1, y_mid + row_h / 2,
           col = "#FAFAFA", border = NA)
    }

    draw_right_text(dat$region[i], label_right - 0.035, y_mid,
                    max_width = label_w - 0.08, cex = 0.53,
                    min_cex = 0.36)

    values <- list(
      list(label = format_p(dat$raw_p[i]), fill = p_fill(dat$raw_p[i]),
           txt = p_text_col(dat$raw_p[i])),
      list(label = format_pct(dat$raw_pct_diff[i]),
           fill = pct_fill(dat$raw_pct_diff[i]),
           txt = pct_text_col(dat$raw_pct_diff[i])),
      list(label = format_p(dat$etiv_p[i]), fill = p_fill(dat$etiv_p[i]),
           txt = p_text_col(dat$etiv_p[i])),
      list(label = format_pct(dat$etiv_pct_diff[i]),
           fill = pct_fill(dat$etiv_pct_diff[i]),
           txt = pct_text_col(dat$etiv_pct_diff[i]))
    )

    for (j in seq_along(values)) {
      rect(cell_x[j], y_mid - row_h / 2, cell_x[j] + cell_w,
           y_mid + row_h / 2, col = values[[j]]$fill,
           border = "#FFFFFF", lwd = 0.45)
      draw_center_text(values[[j]]$label, cell_x[j] + cell_w / 2, y_mid,
                       max_width = cell_w * 0.92, cex = 0.47,
                       min_cex = 0.34, col = values[[j]]$txt)
    }
  }

  segments(cell_x[3] - block_gap / 2, header_y + 0.10,
           cell_x[3] - block_gap / 2,
           data_top - nrow(dat) * row_h,
           col = "#D6D6D6", lwd = 0.75)
}

draw_publication_cerebellum <- function(res, file_base) {
  width_in <- 7.2
  height_in <- 8.4

  total <- res[res$panel == "Total", , drop = FALSE]
  right <- res[res$panel == "Right", , drop = FALSE]
  left <- res[res$panel == "Left", , drop = FALSE]

  draw_body <- function() {
    par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", family = "sans")
    plot.new()
    plot.window(xlim = c(0, width_in), ylim = c(0, height_in))

    text(0.18, 8.22,
         "Cerebellar volume differences before and after eTIV normalization",
         adj = c(0, 0.5), cex = 0.72, font = 2, col = "#111111")

    left_x0 <- 0.18
    left_x1 <- 3.52
    right_x0 <- 3.72
    right_x1 <- 7.06

    draw_panel(
      total, left_x0, left_x1, "A", "Total cerebellum",
      title_y = 7.76, group_y = 7.34, header_y = 7.10, data_top = 6.94,
      row_h = 0.172
    )
    draw_panel(
      right, right_x0, right_x1, "B", "Right cerebellum",
      title_y = 7.76, group_y = 7.34, header_y = 7.10, data_top = 6.94,
      row_h = 0.172
    )
    draw_panel(
      left, left_x0, left_x1, "C", "Left cerebellum",
      title_y = 3.88, group_y = 3.46, header_y = 3.22, data_top = 3.06,
      row_h = 0.172
    )

    draw_legend(
      x = 4.02, y = 2.58, title = "p value",
      labels = c("<.001", "<.01", "<.05", "<.10", ">=.10"),
      fills = c("#006D2C", "#31A354", "#74C476", "#C7E9C0", "#F2F2F2"),
      box_w = 0.24
    )
    draw_legend(
      x = 4.02, y = 1.74, title = "% difference",
      labels = c("<=-10", "-10 to -5", "-5 to -1", "-1 to 2",
                 "2 to 5", "5 to 10", "10 to 20", ">=20"),
      fills = c("#E34A33", "#FDBB84", "#FEE8C8", "#F7FBFF",
                "#C6DBEF", "#6BAED6", "#3182BD", "#08306B"),
      box_w = 0.22
    )
    text(7.03, 0.36, "% difference = boys relative to girls",
         adj = c(1, 0.5), cex = 0.46, col = "#555555")
  }

  png_file <- file.path(output_dir, paste0(file_base, ".png"))
  tif_file <- file.path(output_dir, paste0(file_base, ".tif"))
  pdf_file <- file.path(output_dir, paste0(file_base, ".pdf"))

  png(png_file, width = width_in, height = height_in, units = "in",
      res = 300, type = "cairo")
  draw_body()
  dev.off()

  tiff(tif_file, width = width_in, height = height_in, units = "in",
       res = 600, compression = "lzw", type = "cairo")
  draw_body()
  dev.off()

  pdf(pdf_file, width = width_in, height = height_in,
      family = "Helvetica", useDingbats = FALSE)
  draw_body()
  dev.off()

  c(png = png_file, tif = tif_file, pdf = pdf_file,
    width_in = width_in, height_in = height_in)
}

cerebellum_data <- read_xlsx_sheet_base(input_file, worksheet_name)
cerebellum_results <- compute_cerebellum_results(cerebellum_data)

write.csv(
  cerebellum_results,
  file.path(output_dir, "cerebellum_heatmap_results.csv"),
  row.names = FALSE
)

created_files <- draw_publication_cerebellum(
  cerebellum_results,
  "cerebellum_heatmap_publication"
)

print(created_files)
