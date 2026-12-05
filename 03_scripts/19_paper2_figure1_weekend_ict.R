# Paper 2 | Figure 1 | Marginal 95% CIs | Read-only reporting; no new models
# Fixed accepted Script 18 build; no file-selection dialogue.
library(ggplot2)

# ---- Paths ----
phd_root <- path.expand("~/phd")
build_dir <- file.path(phd_root, "output/private/inferential_modeling/2022",
                       "manuscript_reporting_script18",
                       "run_20261125_200747_pid97474_build")
source_name <- "34a_S18_ALL_PRIMARY_FITTED_CONTRASTS.csv"
expected_md5 <- "6ce3b63cac6170d9809098ac5df76b7a"
font_family <- "sans"

# ---- Read the frozen source (CSV preferred, ZIP if necessary) ----
source_path <- file.path(build_dir, source_name)
if (!file.exists(source_path)) {
  archives <- list.files(build_dir, pattern = "[.]zip$", full.names = TRUE,
                         ignore.case = TRUE)
  if (length(archives) != 1L) {
    stop("Expected the source CSV or exactly one ZIP in: ", build_dir)
  }
  members <- unzip(archives, list = TRUE)$Name
  member <- members[basename(members) == source_name]
  stopifnot(length(member) == 1L)
  tmp <- tempfile("s18_"); dir.create(tmp)
  source_path <- unzip(archives, files = member, exdir = tmp)
}
stopifnot(file.exists(source_path),
          identical(unname(tools::md5sum(source_path)), expected_md5))
d <- read.csv(source_path, stringsAsFactors = FALSE, check.names = FALSE)
required <- c("model", "outcome", "term", "rf_original_pisa_code",
              "estimate", "se", "df", "ci_lower", "ci_upper",
              "complete_df_policy", "p_method", "primary_joint_factor_p_not_category_p")
stopifnot(all(required %in% names(d)))

# ---- Select only accepted O1 category contrasts ----
codes <- c("ST326Q03JA", "ST326Q06JA")
x <- d[d$model == "O1_out_of_school_core" & d$rf_original_pisa_code %in% codes, required]
stopifnot(nrow(x) == 48L, all(is.finite(x$estimate)),
          all(is.finite(x$se) & x$se > 0),
          all(x$p_method == "BARNARD_RUBIN_SENSITIVITY_NOT_FINAL"),
          all(tolower(as.character(x$primary_joint_factor_p_not_category_p)) == "true"))
labels_long <- c("Up to 1 hour", "More than 1 hour and up to 2 hours",
                 paste0("More than ", 2:6, " hours and up to ", 3:7, " hours"),
                 "More than 7 hours")
# Duration bands are (lower, upper], not exact hours.
labels_short <- c("\u22641", "1\u20132", "2\u20133", "3\u20134",
                  "4\u20135", "5\u20136", "6\u20137", ">7")
prefix <- ifelse(x$rf_original_pisa_code == codes[1],
                 "st_digital_learning_weekend_hours", "st_digital_leisure_weekend_hours")
stopifnot(all(startsWith(x$term, prefix)))
x$category_original <- substring(x$term, nchar(prefix) + 1L)
x$category <- factor(x$category_original, levels = labels_long, labels = labels_short)
stopifnot(!anyNA(x$category), !anyNA(x$outcome),
          setequal(x$outcome, c("MATH", "READ", "SCIE")),
          all(table(x$outcome, x$rf_original_pisa_code, x$category) == 1L))

# ---- Uncertainty: reconciled primary-convention marginal 95% CIs ----
# All 48 source rows independently matched original Script 10, including df
# and CI endpoints. Preserve the original review-gated p_method metadata.
# Running this version adopts these intervals for manuscript reporting only.
stopifnot(all(x$complete_df_policy == "design_79"),
          all(is.finite(x$df) & x$df > 0 & x$df <= 79),
          all(is.finite(x$ci_lower) & is.finite(x$ci_upper)))
critical_t <- qt(0.975, df = x$df)
stopifnot(all(abs(x$ci_lower - (x$estimate - critical_t * x$se)) < 1e-8),
          all(abs(x$ci_upper - (x$estimate + critical_t * x$se)) < 1e-8))
x$lower <- x$ci_lower
x$upper <- x$ci_upper
x$interval_convention <- paste("Marginal 95% Barnard-Rubin CI;",
                               "complete-data reference design_79;",
                               "not multiplicity adjusted")

# ---- Panels and plotting ----
domains <- c(MATH = "Mathematics", READ = "Reading", SCIE = "Science")
activities <- c(ST326Q03JA = "Digital learning", ST326Q06JA = "Digital leisure")
panel_levels <- paste0(letters[1:6], "  ", rep(unname(domains), each = 2),
                       " - ", rep(unname(activities), 3))
panel_idx <- (match(x$outcome, names(domains)) - 1L) * 2L +
  match(x$rf_original_pisa_code, names(activities))
x$panel <- factor(panel_levels[panel_idx], levels = panel_levels)
x <- x[order(x$panel, x$category), ]
y_limits <- c(floor(min(0, x$lower)/10)*10, ceiling(max(0, x$upper)/10)*10)
p <- ggplot(x, aes(category, estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.35, colour = "grey35") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.20, linewidth = 0.40, colour = "black") +
  geom_point(size = 1.9, shape = 16, colour = "black") +
  facet_wrap(vars(panel), ncol = 2, scales = "fixed") +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(breaks = seq(ceiling(y_limits[1]/20)*20, floor(y_limits[2]/20)*20, by = 20),
                     limits = y_limits, expand = expansion(mult = 0.05)) +
  labs(x = "Reported weekend duration category (hours per weekend day)",
       y = "Adjusted achievement contrast (PISA points)") +
  theme_classic(base_size = 10, base_family = font_family) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 10, face = "bold", hjust = 0),
        axis.text = element_text(size = 9, colour = "black"),
        axis.title = element_text(size = 10, colour = "black"),
        axis.line = element_line(linewidth = 0.35),
        axis.ticks = element_line(linewidth = 0.35),
        axis.ticks.length = grid::unit(1.3, "mm"),
        panel.spacing = grid::unit(4, "mm"),
        plot.margin = margin(4, 5, 4, 4, unit = "mm"),
        plot.background = element_rect(fill = "white", colour = NA))


# ---- Final EAIT Figure 1 publication artwork ----
# Read-only reporting: no new estimation or changes to CIs.
# Native macOS Quartz: no Cairo or XQuartz required.
# Previous figure outputs and frozen analytical results are preserved.

if (Sys.info()[["sysname"]] != "Darwin" || !capabilities("aqua")) {
  stop("This export script requires native macOS Quartz support.")
}

eait_dir <- file.path(
  phd_root,
  "output/private/paper_2_outputs",
  paste0("figure_1_EAIT_", format(Sys.time(), "%Y%m%d_%H%M%S"))
)

stopifnot(!dir.exists(eait_dir))
dir.create(eait_dir, recursive = TRUE)
stopifnot(dir.exists(eait_dir))

# ---- Graphics export function ----

export_quartz <- function(path, type, dpi = 1200) {
  stopifnot(!file.exists(path))
  
  previous <- grDevices::dev.cur()
  
  grDevices::quartz(
    type = type,
    file = path,
    width = 174/25.4,
    height = 155/25.4,
    dpi = dpi,
    bg = "white"
  )
  
  device <- grDevices::dev.cur()
  
  if (device == previous) {
    stop("Quartz failed to open: ", type)
  }
  
  on.exit(grDevices::dev.off(device), add = TRUE)
  print(p)
}

# ---- Publication-quality artwork ----

# 1200 dpi TIFF for journal production
export_quartz(
  file.path(eait_dir, "Fig1.tiff"),
  "tiff", dpi = 1200
)

# 1200 dpi PNG for insertion into Word
export_quartz(
  file.path(eait_dir, "Fig1.png"),
  "png", dpi = 1200
)

# Vector PDF for inspection and archiving
export_quartz(
  file.path(eait_dir, "Fig1.pdf"),
  "pdf"
)

# ---- Reproducibility records ----

write.csv(
  x,
  file.path(eait_dir, "Fig1_plot_data.csv"),
  row.names = FALSE
)

saveRDS(
  p,
  file.path(eait_dir, "Fig1_ggplot.rds")
)

writeLines(
  c(
    "Paper 2 | Figure 1 | Final EAIT publication artwork",
    paste("Export date:", Sys.time()),
    paste("Source build:", build_dir),
    paste("Source MD5:", expected_md5),
    "48 O1 contrasts; marginal 95% Barnard-Rubin CIs; design_79.",
    "Not multiplicity adjusted; primary tests are whole-factor tests.",
    "Prior reconciliation against original Script 10 coefficient CSV (MD5 80c0d3dd6d25654bb234505ae162190a).",
    "Script 10 signed estimation policy MD5: b9303adffd53e657af13037602234046.",
    "Original review-gated p_method preserved; manuscript reporting only.",
    "No new model estimates or statistical tests.",
    "Artwork dimensions: 174 x 155 mm.",
    "Raster resolution: 1200 dpi.",
    "Graphics device: native macOS Quartz.",
    paste("R version:", R.version.string),
    paste("ggplot2 version:", packageVersion("ggplot2"))
  ),
  file.path(eait_dir, "Fig1_provenance.txt")
)

writeLines(
  capture.output(sessionInfo()),
  file.path(eait_dir, "Fig1_session_info.txt")
)

# ---- Final output verification ----

expected_files <- c(
  "Fig1.tiff",
  "Fig1.png",
  "Fig1.pdf",
  "Fig1_plot_data.csv",
  "Fig1_ggplot.rds",
  "Fig1_provenance.txt",
  "Fig1_session_info.txt"
)

exports_eait <- file.path(eait_dir, expected_files)

stopifnot(
  all(file.exists(exports_eait)),
  all(file.info(exports_eait)$size > 0)
)

print(file.info(exports_eait)[, "size", drop = FALSE])

message("EAIT Figure 1 exports saved in: ", eait_dir)

# ---- Display figure and open output folder ----

print(p)

if (interactive()) {
  system2("open", shQuote(eait_dir), wait = FALSE)
}

# ---- Graphics software citation ----

print(packageVersion("ggplot2"))
print(citation("ggplot2"))
