# Create one merged cortical + subcortical heatmap at 5 inches wide.
# Open this file in RStudio and run it from top to bottom.
# It uses the results table created by create_welch_heatmaps.R.

output_dir <- "C:/Users/badal/Documents/Codex/2026-06-23/a-key-methodological-issue-concerns-the/outputs"
results_csv <- file.path(output_dir, "welch_heatmap_results.csv")

if (!file.exists(results_csv)) {
  stop("Missing results file: ", results_csv,
       "\nPlease run create_welch_heatmaps.R first.")
}

all_results <- read.csv(results_csv, stringsAsFactors = FALSE, check.names = FALSE)

section_order <- c("Cortical regions", "Subcortical regions")
plot_results <- all_results[all_results$group %in% section_order, , drop = FALSE]
plot_results$group <- factor(plot_results$group, levels = section_order)
plot_results <- plot_results[order(plot_results$group), , drop = FALSE]
plot_results$group <- as.character(plot_results$group)

write.csv(
  plot_results,
  file.path(output_dir, "welch_heatmap_cortical_subcortical_merged_results.csv"),
  row.names = FALSE
)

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
  if (!is.na(p) && p < 0.001) "#FFFFFF" else "#111111"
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
  if (!is.na(x) && (x <= -10 || x >= 10)) "#FFFFFF" else "#111111"
}

draw_fit_text <- function(label, x, y, max_width, cex = 0.38,
                          min_cex = 0.24, adj = c(1, 0.5), ...) {
  cex_use <- cex
  while (strwidth(label, cex = cex_use, font = 1) > max_width &&
         cex_use > min_cex) {
    cex_use <- cex_use - 0.01
  }
  text(x, y, label, cex = cex_use, adj = adj, ...)
}

draw_color_key <- function(x, y, title, labels, fills) {
  box_w <- 0.13
  gap <- 0.015
  text(x, y + 0.10, title, adj = c(0, 0.5), cex = 0.34, font = 2)
  for (i in seq_along(fills)) {
    x0 <- x + (i - 1) * (box_w + gap)
    rect(x0, y - 0.02, x0 + box_w, y + 0.08,
         col = fills[i], border = "#FFFFFF", lwd = 0.4)
    text(x0 + box_w / 2, y - 0.055, labels[i], cex = 0.24, srt = 90,
         adj = c(1, 0.5), xpd = NA)
  }
}

draw_merged_heatmap <- function(res, file_base) {
  width_in <- 5
  row_h <- 0.165
  section_h <- 0.22
  top_h <- 0.82
  legend_h <- 0.63
  height_in <- top_h + legend_h + nrow(res) * row_h +
    length(unique(res$group)) * section_h

  draw_one <- function(device_fun, file, ...) {
    device_fun(file, width = width_in, height = height_in, units = "in",
               res = 300, ...)
    on.exit(dev.off())

    par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", family = "sans")
    plot.new()
    plot.window(xlim = c(0, width_in), ylim = c(0, height_in))

    x_left <- 0.08
    x_right <- 4.92
    label_right <- 1.98
    cell_start <- 2.03
    cell_gap <- 0.018
    block_gap <- 0.075
    cell_w <- (x_right - cell_start - block_gap - 3 * cell_gap) / 4
    cell_x <- c(
      cell_start,
      cell_start + cell_w + cell_gap,
      cell_start + 2 * (cell_w + cell_gap) + block_gap,
      cell_start + 3 * (cell_w + cell_gap) + block_gap
    )

    y <- height_in - 0.16
    rect(x_left, y - 0.30, x_right, y, col = "#111111", border = NA)
    text((x_left + x_right) / 2, y - 0.15,
         "Cortical and subcortical regions",
         col = "#FFFFFF", cex = 0.66, font = 2)

    y <- y - 0.43
    text(mean(c(cell_x[1], cell_x[2] + cell_w)), y, "Non-normalized",
         cex = 0.42, font = 2, col = "#444444")
    text(mean(c(cell_x[3], cell_x[4] + cell_w)), y, "eTIV-normalized",
         cex = 0.42, font = 2, col = "#444444")

    y <- y - 0.18
    headers <- c("p value", "% diff", "p value", "% diff")
    for (j in seq_along(headers)) {
      text(cell_x[j] + cell_w / 2, y, headers[j],
           cex = 0.38, font = 2, col = "#555555")
    }

    y <- y - 0.14
    for (section in section_order) {
      section_rows <- res[res$group == section, , drop = FALSE]
      if (nrow(section_rows) == 0) next

      rect(x_left, y - section_h, x_right, y,
           col = "#D9D9D9", border = "#FFFFFF", lwd = 0.4)
      text((x_left + x_right) / 2, y - section_h / 2, section,
           cex = 0.43, font = 2, col = "#111111")
      y <- y - section_h

      for (i in seq_len(nrow(section_rows))) {
        row <- section_rows[i, , drop = FALSE]
        y_mid <- y - row_h / 2
        draw_fit_text(row$region, label_right - 0.03, y_mid,
                      max_width = label_right - x_left - 0.08,
                      cex = 0.36, col = "#333333")

        values <- list(
          list(label = format_p(row$raw_p), fill = p_fill(row$raw_p),
               txt = p_text_col(row$raw_p)),
          list(label = format_pct(row$raw_pct_diff),
               fill = pct_fill(row$raw_pct_diff),
               txt = pct_text_col(row$raw_pct_diff)),
          list(label = format_p(row$etiv_p), fill = p_fill(row$etiv_p),
               txt = p_text_col(row$etiv_p)),
          list(label = format_pct(row$etiv_pct_diff),
               fill = pct_fill(row$etiv_pct_diff),
               txt = pct_text_col(row$etiv_pct_diff))
        )

        for (j in seq_along(values)) {
          rect(cell_x[j], y_mid - row_h / 2, cell_x[j] + cell_w,
               y_mid + row_h / 2, col = values[[j]]$fill,
               border = "#FFFFFF", lwd = 0.4)
          text(cell_x[j] + cell_w / 2, y_mid, values[[j]]$label,
               cex = 0.31, col = values[[j]]$txt)
        }
        y <- y - row_h
      }
    }

    draw_color_key(
      x = x_left, y = 0.35, title = "p value",
      labels = c("<.001", "<.01", "<.05", "<.10", ">=.10"),
      fills = c("#006D2C", "#31A354", "#74C476", "#C7E9C0", "#F2F2F2")
    )
    draw_color_key(
      x = 1.63, y = 0.35, title = "% difference",
      labels = c("<=-10", "-5", "-1", "0", "2", "5", "10", ">=20"),
      fills = c("#E34A33", "#FDBB84", "#FEE8C8", "#F7FBFF",
                "#C6DBEF", "#6BAED6", "#3182BD", "#08306B")
    )
    text(4.86, 0.16, "% diff = boys vs girls",
         adj = c(1, 0.5), cex = 0.31, col = "#555555")
  }

  png_file <- file.path(output_dir, paste0(file_base, ".png"))
  tif_file <- file.path(output_dir, paste0(file_base, ".tif"))
  draw_one(png, png_file, type = "cairo")
  draw_one(tiff, tif_file, compression = "lzw")

  c(png = png_file, tif = tif_file, width_in = width_in, height_in = height_in)
}

created_files <- draw_merged_heatmap(
  plot_results,
  "welch_heatmap_cortical_subcortical_merged_5in"
)

print(created_files)
