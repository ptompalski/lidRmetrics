# Run from the repository root. Optionally pass original and Phase 8 summary.csv paths.
args <- commandArgs(trailingOnly = TRUE)
data_path <- "benchmarks/megaplot-windows.csv"
builds <- c("Original R", "Phase 8 (R + C++)")
if (!length(args) %in% c(0L, 2L)) {
  stop("Usage: Rscript benchmarks/plot-megaplot.R [original-summary.csv phase8-summary.csv]")
}

measurements <- if (length(args)) {
  do.call(rbind, Map(function(path, build) {
    data.frame(build, utils::read.csv(path, stringsAsFactors = FALSE))
  }, args, builds))
} else {
  utils::read.csv(data_path, stringsAsFactors = FALSE)
}

original <- measurements[measurements$build == builds[1L], ]
phase8 <- measurements[measurements$build == builds[2L], ]
stopifnot(nrow(original) == 18L, nrow(phase8) == 18L,
          !anyDuplicated(original$case), !anyDuplicated(phase8$case),
          setequal(original$case, phase8$case), all(original$level == "pixel"),
          all(original$dataset == "lidR-Megaplot.laz"), all(original$repeats == 7L),
          all(measurements$parity == "pass"),
          all(is.finite(measurements$median_s) & measurements$median_s > 0))
phase8 <- phase8[match(original$case, phase8$case), ]
matching <- c("case", "level", "metric", "dataset", "points", "parameters", "repeats")
stopifnot(isTRUE(all.equal(original[matching], phase8[matching], check.attributes = FALSE)))
if (length(args)) utils::write.csv(measurements, data_path, row.names = FALSE)

plot_megaplot <- function(original, phase8) {
  sets <- startsWith(original$metric, "set")
  functions <- which(!sets)
  individual <- functions[order(original$median_s[functions], decreasing = TRUE)]
  groups <- which(sets)[order(original$metric[sets])]
  ordered <- c(individual, groups)
  data <- data.frame(row = c(20:6, 4:2),
                     metric = paste0("metrics_", original$metric[ordered], "()"),
                     original = original$median_s[ordered], cpp = phase8$median_s[ordered])
  ticks <- as.vector(outer(c(1, 3), 10^(-4:3)))
  timings <- c(data$original, data$cpp)
  tick_range <- c(max(ticks[ticks <= min(timings)]), min(ticks[ticks >= max(timings)]))
  ticks <- sort(ticks[ticks >= tick_range[1L] & ticks <= tick_range[2L]])
  # Position the labels and time columns outside the interval occupied by the dumbbells.
  log_range <- log10(tick_range)
  at <- function(fraction) 10^(log_range[1L] + diff(log_range) * fraction)
  label_x <- at(-0.55)
  original_x <- at(1.24)
  cpp_x <- at(1.63)
  speedup_x <- at(1.90)
  ink <- "#172B37"
  line <- "#DCE5E7"
  original_color <- "#A74432"
  cpp_color <- "#006B67"
  elapsed <- function(seconds) {
    ifelse(seconds < 1, sprintf("%.0f ms", 1000 * seconds), sprintf("%.2f s", seconds))
  }

  ggplot2::ggplot(data, ggplot2::aes(y = row)) +
    ggplot2::annotate("segment", x = ticks, xend = ticks, y = 1.5, yend = 20.5,
                      colour = line, linewidth = 0.35) +
    ggplot2::geom_hline(yintercept = c(5.5, 21.5), colour = line, linewidth = 0.35) +
    ggplot2::geom_segment(ggplot2::aes(x = original, xend = cpp, yend = row),
                          colour = "#99ADB0", linewidth = 0.65) +
    ggplot2::geom_point(ggplot2::aes(x = original), shape = 21, fill = "white",
                        colour = original_color, size = 3.5, stroke = 0.85) +
    ggplot2::geom_point(ggplot2::aes(x = cpp), shape = 18, colour = cpp_color, size = 3) +
    ggplot2::geom_text(ggplot2::aes(x = label_x, label = metric), hjust = 0,
                       family = "mono", size = 3.5, colour = ink) +
    ggplot2::geom_text(ggplot2::aes(x = original_x, label = elapsed(original)),
                       hjust = 1, size = 3.7, colour = original_color) +
    ggplot2::geom_text(ggplot2::aes(x = cpp_x, label = elapsed(cpp)),
                       hjust = 1, size = 3.7, colour = cpp_color) +
    ggplot2::geom_text(ggplot2::aes(x = speedup_x, label = sprintf("%.2f\u00d7", original / cpp)),
                       hjust = 1, size = 3.7, fontface = "bold", colour = ink) +
    ggplot2::annotate("text", x = label_x, y = c(21, 5),
                      label = c("Individual metrics", "Metric sets"), hjust = 0,
                      fontface = "bold", size = 4.1, colour = ink) +
    ggplot2::annotate("text", x = at(0.5), y = 22.05, label = "Elapsed time (log scale)",
                      size = 3.65, colour = "#52636C") +
    ggplot2::annotate("text", x = c(original_x, cpp_x, speedup_x), y = 22.05,
                      label = c("Original R", "C++ implementation", "Speedup"),
                      hjust = 1, size = 3.65, fontface = "bold",
                      colour = c(original_color, cpp_color, ink)) +
    ggplot2::scale_x_log10(limits = at(c(-0.55, 1.90)), breaks = ticks,
                           labels = elapsed, expand = ggplot2::expansion(mult = 0)) +
    ggplot2::scale_y_continuous(limits = c(1.5, 22.55), breaks = NULL,
                                expand = ggplot2::expansion(mult = 0)) +
    ggplot2::labs(title = "Processing time by function", x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(size = 22, face = "bold", colour = ink,
                                                      margin = ggplot2::margin(b = 12)),
                   axis.text.x = ggplot2::element_text(size = 9, colour = "#52636C"),
                   plot.margin = ggplot2::margin(17, 20, 13, 20))
}

figure <- plot_megaplot(original, phase8)
ggplot2::ggsave("benchmarks/megaplot-processing-times.svg", figure, device = grDevices::svg,
                width = 11, height = 8.4, bg = "white")
