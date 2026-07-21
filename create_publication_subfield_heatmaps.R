# Publication-style combined subfield heatmap.
# Open this file in RStudio and run it from top to bottom.
# Visible figure labels use "p value" only.

output_dir <- "C:/Users/badal/Documents/Codex/2026-06-23/a-key-methodological-issue-concerns-the/outputs"
main_results_csv <- file.path(output_dir, "welch_heatmap_results.csv")
brainstem_thalamus_csv <- file.path(output_dir, "welch_heatmap_brainstem_thalamus_results.csv")

if (!file.exists(main_results_csv)) {
  stop("Missing results file: ", main_results_csv,
       "\nPlease run create_welch_heatmaps.R first.")
}
if (!file.exists(brainstem_thalamus_csv)) {
  stop("Missing results file: ", brainstem_thalamus_csv,
       "\nPlease run create_brainstem_thalamus_welch_heatmaps.R first.")
}

main_results <- read.csv(main_results_csv, stringsAsFactors = FALSE, check.names = FALSE)
brainstem_thalamus <- read.csv(brainstem_thalamus_csv, stringsAsFactors = FALSE, check.names = FALSE)

panel_order <- c(
  "Hippocampal subfields",
  "Amygdala subfields",
  "Thalamus subfields",
  "Brainstem subfields"
)

plot_results <- rbind(
  main_results[main_results$group %in% panel_order, , drop = FALSE],
  brainstem_thalamus[brainstem_thalamus$group %in% panel_order, , drop = FALSE]
)
plot_results$panel_order <- match(plot_results$group, panel_order)
plot_results$original_order <- seq_len(nrow(plot_results))
plot_results <- plot_results[order(plot_results$panel_order, plot_results$original_order), ]
plot_results$panel_order <- NULL
plot_results$original_order <- NULL

write.csv(
  plot_results,
  file.path(output_dir, "welch_heatmap_subfield_combined_results.csv"),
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
                       title_y, group_y, header_y, data_top, row_h,
                       label_cex = 0.56, cell_cex = 0.50) {
  label_w <- 1.18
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
                    max_width = label_w - 0.08, cex = label_cex,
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
                       max_width = cell_w * 0.92, cex = cell_cex,
                       min_cex = 0.34, col = values[[j]]$txt)
    }
  }

  segments(cell_x[3] - block_gap / 2, header_y + 0.10,
           cell_x[3] - block_gap / 2,
           data_top - nrow(dat) * row_h,
           col = "#D6D6D6", lwd = 0.75)
}

draw_publication_subfields <- function(res, file_base) {
  width_in <- 7.2
  height_in <- 9.2

  hippocampal <- res[res$group == "Hippocampal subfields", , drop = FALSE]
  amygdala <- res[res$group == "Amygdala subfields", , drop = FALSE]
  thalamus <- res[res$group == "Thalamus subfields", , drop = FALSE]
  brainstem <- res[res$group == "Brainstem subfields", , drop = FALSE]

  draw_body <- function() {
    par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", family = "sans")
    plot.new()
    plot.window(xlim = c(0, width_in), ylim = c(0, height_in))

    text(0.18, 9.03,
         "Subfield volume differences before and after eTIV normalization",
         adj = c(0, 0.5), cex = 0.72, font = 2, col = "#111111")

    left_x0 <- 0.18
    left_x1 <- 3.52
    right_x0 <- 3.72
    right_x1 <- 7.06

    draw_panel(
      hippocampal, left_x0, left_x1, "A", "Hippocampal subfields",
      title_y = 8.58, group_y = 8.16, header_y = 7.92, data_top = 7.76,
      row_h = 0.205, label_cex = 0.53, cell_cex = 0.47
    )
    draw_panel(
      amygdala, right_x0, right_x1, "B", "Amygdala subfields",
      title_y = 8.58, group_y = 8.16, header_y = 7.92, data_top = 7.76,
      row_h = 0.235, label_cex = 0.54, cell_cex = 0.48
    )
    draw_panel(
      thalamus, left_x0, left_x1, "C", "Thalamic subfields",
      title_y = 5.05, group_y = 4.63, header_y = 4.39, data_top = 4.23,
      row_h = 0.137, label_cex = 0.48, cell_cex = 0.41
    )
    draw_panel(
      brainstem, right_x0, right_x1, "D", "Brainstem subfields",
      title_y = 5.05, group_y = 4.63, header_y = 4.39, data_top = 4.23,
      row_h = 0.255, label_cex = 0.55, cell_cex = 0.50
    )

    draw_legend(
      x = 4.05, y = 1.85, title = "p value",
      labels = c("<.001", "<.01", "<.05", "<.10", ">=.10"),
      fills = c("#006D2C", "#31A354", "#74C476", "#C7E9C0", "#F2F2F2"),
      box_w = 0.24
    )
    draw_legend(
      x = 4.05, y = 1.10, title = "% difference",
      labels = c("<=-10", "-10 to -5", "-5 to -1", "-1 to 2",
                 "2 to 5", "5 to 10", "10 to 20", ">=20"),
      fills = c("#E34A33", "#FDBB84", "#FEE8C8", "#F7FBFF",
                "#C6DBEF", "#6BAED6", "#3182BD", "#08306B"),
      box_w = 0.22
    )
    text(7.03, 0.40, "% difference = boys relative to girls",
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

created_files <- draw_publication_subfields(
  plot_results,
  "subfield_heatmaps_publication"
)

print(created_files)
