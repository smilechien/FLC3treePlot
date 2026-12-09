 #assign themes to nodesoptions(shiny.maxRequestSize = 50 * 1024^2)


# app.R — shinyapps.io-ready FLCA / community comparison demo
# Converted from standalone R script: no local Windows paths, no remote readLines dependency.

 #assign themes to nodesoptions(shiny.maxRequestSize = 50 * 1024^2)


# app.R — shinyapps.io-ready FLCA / community comparison demo
# Converted from standalone R script: no local Windows paths, no remote readLines dependency.

options(shiny.maxRequestSize = 50 * 1024^2)
options(install.packages.compile.from.source = "never")

required_pkgs <- c("shiny", "DT", "igraph", "dplyr", "tibble", "readr", "circlize")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing required packages: ", paste(missing_pkgs, collapse = ", "),
    ". Install before deployment, e.g. install.packages(c(",
    paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "), type = 'binary')",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(shiny)
  library(DT)
  library(igraph)
  library(dplyr)
  library(tibble)
  library(readr)
})

# Embedded SSplot panel from renderSSplot.R; this app is self-contained.
render_panel <- function(
  sil_df,
  nodes0,
  results = NULL,                 # optional table with "OVERALL" and per-cluster rows
  res     = NULL,                 # optional list with res$W_km (weighted adjacency)
  nodes   = NULL,                 # optional nodes with value/value2 labels
  top_n   = NULL,                 # show top N rows (by value then SS). NULL = all
  font_scale = 1.30,
  aac_col = "#A23B3B",
  aac_side = c("left","right"),   # where to print AAC numbers relative to arrows
  show_cluster_aac = TRUE,       # show the second AAC=... cluster summary
  gap_AAC_to_arrow_frac = 0.18,   # AAC ↔ arrows gap (fraction of plot width)
  gap_label_to_AAC_frac = 0.11,   # left labels ↔ AAC gap (fraction of plot width)
  neighbor_side = c("right","left"),     # which bar edge to anchor to (tip/start)
  neighbor_on_bar = TRUE,                 # <— NEW: draw label ON the colored bar
  neighbor_inset_frac_of_bar = 0.02,      # inset (as fraction of that bar's length)
  neighbor_at_bar_end = TRUE,             # ignored when neighbor_on_bar = TRUE
  neighbor_gap_frac   = 0.020,            # used only when drawing outside the bar
  footer_label = sprintf("Made at raschonline.com/raschonline/cbpkano.asp?cbp=FLCA2allfiles on %s", Sys.Date()),
  footer_adj   = 0,
  footer_col   = "grey30"
) {
  aac_side <- match.arg(aac_side)
  neighbor_side <- match.arg(neighbor_side)






  # scales
  S <- function(x) x * font_scale
  labels_cex <- S(0.84); header_cex <- S(1.35); row3_cex <- S(1.20)
  over_cex <- S(1.30); right_cex <- S(1.25); aac_cex <- S(1.15)
  axis_cex <- S(1.00); title_cex <- S(1.10); footer_cex <- S(0.90)

  stopifnot(is.data.frame(sil_df), "name" %in% names(sil_df), "sil_width" %in% names(sil_df))
  if (is.null(top_n)) top_n <- nrow(sil_df)

  # helpers
  f2 <- function(x, d = 2) {
    x <- suppressWarnings(as.numeric(x))
    if (!is.finite(x)) return("")
    sprintf(paste0("%.", d, "f"), x)
  }

  clampU <- function(x, usr, pad = 0.01) {
    w <- diff(usr[1:2]); left <- usr[1] + pad*w; right <- usr[2] - pad*w
    pmax(pmin(x, right), left)
  }
  map_lwd <- function(w, lmin = 1.2, lmax = 4) {
    ifelse(!is.finite(w), 1.2, {
      w0 <- pmax(0, w); w1 <- w0 / (stats::quantile(w0, 0.95, na.rm = TRUE) + 1e-9)
      pmin(lmax, pmax(lmin, 1 + 3 * w1))
    })
  }
  measure_text_inches <- function(lbls, cex = 1) {
    out <- tryCatch(suppressWarnings(max(strwidth(as.character(lbls), units = "inches", cex = cex))),
                    error = function(e) NA_real_)
    if (is.finite(out)) out else 3
  }
  split_bold_left <- function(s) {
    m <- regexpr("\\s*\\(", s)
    if (m[1] > 0) { left <- substr(s, 1, m[1]-1); right <- substr(s, m[1], nchar(s)) } else { left <- s; right <- "" }
    list(left = left, right = right)
  }
  draw_mixed_right <- function(x, y, s, cex = labels_cex, col_left = "black", col_right = "black") {
    pr <- split_bold_left(s); wr <- strwidth(pr$right, units = "user", cex = cex, font = 1)
    text(x, y, pr$right, adj = c(1, 0.5), cex = cex, font = 1, col = col_right, xpd = NA)
    text(x - wr, y, pr$left,  adj = c(1, 0.5), cex = cex, font = 2, col = col_left,  xpd = NA)
  }
  to_user_dx <- function(dx_in) grconvertX(dx_in, "inches", "user") - grconvertX(0, "inches", "user")

  place_row_fit <- function(lbls, y, cols, cex = header_cex,
                            left_pad_in = 0.06, right_pad_in = 0.06, gap_in = 0.06,
                            max_shrink_iter = 8, shrink_factor = 0.94) {
    lbls <- as.character(lbls); cols <- rep_len(cols, length(lbls))
    usr  <- par("usr"); L <- usr[1] + to_user_dx(left_pad_in); R <- usr[2] - to_user_dx(right_pad_in)
    avail <- max(1e-6, R - L)
    cex_try <- cex; iter <- 0
    repeat {
      w_in <- strwidth(lbls, units = "inches", cex = cex_try)
      w_u  <- to_user_dx(w_in); gap_u <- to_user_dx(gap_in)
      need <- sum(w_u) + gap_u * (length(lbls) - 1)
      if (need <= avail || iter >= max_shrink_iter) break
      cex_try <- cex_try * shrink_factor; iter <- iter + 1
    }
    extra <- max(0, avail - (sum(w_u) + gap_u * (length(lbls) - 1)))
    add_per_gap <- if (length(lbls) > 1) extra / (length(lbls) - 1) else 0
    x <- numeric(length(lbls)); x[1] <- L
    for (i in seq_along(lbls)) {
      if (i > 1) x[i] <- x[i-1] + w_u[i-1] + gap_u + add_per_gap
      text(x[i], y, lbls[i], adj = 0, cex = cex_try, font = 2, col = cols[i])
    }
    invisible(x)
  }

  # optional enrichment from nodes
  if (is.data.frame(nodes) && all(c("name","value","value2","carac") %in% names(nodes))) {
    nodes$name <- as.character(nodes$name)
    k  <- if ("name2" %in% names(sil_df)) as.character(sil_df$name2) else as.character(sil_df$name)
    ix <- match(k, nodes$name)
    if (!"value"  %in% names(sil_df)) sil_df$value  <- NA_real_
    if (!"value2" %in% names(sil_df)) sil_df$value2 <- NA_real_
    if (!"carac"  %in% names(sil_df)) sil_df$carac  <- NA_integer_
    ok <- !is.na(ix)
    sil_df$value[ok]  <- nodes$value[ix[ok]]
    sil_df$value2[ok] <- nodes$value2[ix[ok]]
    sil_df$carac[ok]  <- nodes$carac[ix[ok]]
  }

  # cluster coercion + optional cols
  if ("carac" %in% names(sil_df)) {
    sil_df$carac <- suppressWarnings(as.integer(as.character(sil_df$carac)))
  } else if ("cluster" %in% names(sil_df)) {
    sil_df$carac <- suppressWarnings(as.integer(gsub("^C","", as.character(sil_df$cluster))))
  } else stop("`sil_df` needs `carac` or `cluster`.")
  opt <- c("value","value2","wsel","role","neighbor_index","neighbor_name","neighborC")
  for (cc in opt) if (!cc %in% names(sil_df)) sil_df[[cc]] <- NA

  # selection: top-N by value then SS
  TOTAL <- if (is.null(top_n)) nrow(sil_df) else as.integer(top_n)
  if (!is.finite(TOTAL) || TOTAL <= 0) TOTAL <- nrow(sil_df)
  val <- suppressWarnings(as.numeric(sil_df$value))
  ss  <- suppressWarnings(as.numeric(sil_df$sil_width))
  ord <- order(ifelse(is.finite(val), val, -Inf),
               ifelse(is.finite(ss),  ss,  -Inf),
               decreasing = c(TRUE, TRUE), na.last = TRUE)
  sel <- utils::head(seq_len(nrow(sil_df))[ord], TOTAL)
  sil_plot <- sil_df[sel, , drop = FALSE]
  if (!nrow(sil_plot)) { plot.new(); text(0.5, 0.5, "No rows selected", cex = 1.4, font = 2, col = "red"); return(invisible()) }
  sil_plot <- sil_plot[order(sil_plot$carac,
                             -suppressWarnings(as.numeric(sil_plot$value)),
                             -suppressWarnings(as.numeric(sil_plot$sil_width)),
                             na.last = TRUE), , drop = FALSE] %>% as_tibble()

  # ---- AAC (global + per cluster) --------------------------------------------
  base_for_aac  <- if ("value2" %in% names(sil_plot)) sil_plot$value2 else if ("value" %in% names(sil_plot)) sil_plot$value else sil_plot$sil_width
  base_for_aacv <- if ("value"  %in% names(sil_plot)) sil_plot$value  else if ("value2" %in% names(sil_plot)) sil_plot$value2 else sil_plot$sil_width

  AAC_global <- {
    v <- suppressWarnings(as.numeric(base_for_aac)); v <- v[is.finite(v)]
    if (length(v) >= 3) {
      t3 <- sort(v, TRUE)[1:3]; if (min(t3) <= 0) t3 <- t3 + abs(min(t3)) + 1e-3
      r <- (t3[1]/t3[2])/(t3[2]/t3[3]); if (is.finite(r) && r > 0) round(r/(1+r), 2) else NA_real_
    } else NA_real_
  }
  AAC_globalv <- {
    v <- suppressWarnings(as.numeric(base_for_aacv)); v <- v[is.finite(v)]
    if (length(v) >= 3) {
      t3 <- sort(v, TRUE)[1:3]; if (min(t3) <= 0) t3 <- t3 + abs(min(t3)) + 1e-3
      r <- (t3[1]/t3[2])/(t3[2]/t3[3]); if (is.finite(r) && r > 0) round(r/(1+r), 2) else NA_real_
    } else NA_real_
  }

clv <- sort(unique(na.omit(sil_df$carac))) 
aac_by_cluster <- setNames(rep(NA_real_, length(clv)), as.character(clv))

# Choose the base vector depending on which column exists
base_all <- if ("value" %in% names(sil_df)) {
  sil_df$value
} else if ("value2" %in% names(sil_df)) {
  sil_df$value2
} else {
  sil_df$sil_width
}

for (cc in clv) {
  v <- suppressWarnings(as.numeric(base_all[sil_df$carac == cc]))
  v <- v[is.finite(v)]

  if (length(v) == 1) {
    aac_by_cluster[as.character(cc)] <- 0.5

  } else if (length(v) == 2) {
    t3 <- sort(v, decreasing = TRUE)
    if (min(t3) <= 0) t3 <- t3 + abs(min(t3)) + 1e-3
    ratio <- t3[1] / t3[2]
    aac_by_cluster[as.character(cc)] <- ratio / (1 + ratio)

  } else if (length(v) >= 3) {
    t3 <- sort(v, decreasing = TRUE)[1:3]
    if (min(t3) <= 0) t3 <- t3 + abs(min(t3)) + 1e-3
    r <- (t3[1] / t3[2]) / (t3[2] / t3[3])
    if (is.finite(r) && r > 0) {
      aac_by_cluster[as.character(cc)] <- r / (1 + r)
    }
  }
}


  # ---- header / layout --------------------------------------------------------
  SS_overall <- mean(sil_df$sil_width, na.rm = TRUE)
  Qw_overall <- Qu_overall <- D_overall <- QD_overall <- Dmax_over <- QDmax_over <- NA_real_
  if (is.data.frame(results) && "Cluster" %in% names(results)) {
    pick <- function(choices){
      nm <- names(results); i <- match(tolower(choices), tolower(nm)); i <- i[!is.na(i)]; if (length(i)) nm[i[1]] else NULL
    }
    ri <- match("OVERALL", results$Cluster)
    if (is.finite(ri)) {
      cQw <- pick(c("Qw","Q_w","Qweighted","Qw_mean"))
      cQu <- pick(c("Qu","Q_u","Qunweighted","Qu_mean"))
      cSS <- pick(c("SS","Silhouette","MeanSS","AvgSS","S"))
      if (!is.null(cQw)) Qw_overall <- suppressWarnings(as.numeric(results[[cQw]][ri]))
      if (!is.null(cQu)) Qu_overall <- suppressWarnings(as.numeric(results[[cQu]][ri]))
      if (!is.null(cSS)) SS_overall <- suppressWarnings(as.numeric(results[[cSS]][ri]))
      if ("D_GiniSimpson" %in% names(results)) D_overall  <- suppressWarnings(as.numeric(results$D_GiniSimpson[ri]))
      if ("Q_over_D"      %in% names(results)) QD_overall <- suppressWarnings(as.numeric(results$Q_over_D[ri]))
      if ("OneMinus_1_over_k" %in% names(results)) Dmax_over <- suppressWarnings(as.numeric(results$OneMinus_1_over_k[ri]))
      if ("Q_over_Dmax_eff"   %in% names(results)) QDmax_over <- suppressWarnings(as.numeric(results$Q_over_Dmax_eff[ri]))
    }
  }

  build_label <- function(i){
    parts <- c(
      if ("value"  %in% names(sil_plot))  format(sil_plot$value[i],  trim = TRUE, scientific = FALSE) else NULL,
      if ("value2" %in% names(sil_plot))  format(sil_plot$value2[i], trim = TRUE, scientific = FALSE) else NULL,
      f2(sil_plot$sil_width[i]),
      if ("carac"  %in% names(sil_plot)) paste0("C", sil_plot$carac[i]) else NULL
    )
    paste0(sil_plot$name[i], ifelse(is.na(sil_plot$neighborC[i]), "", paste0("#", sil_plot$neighborC[i])), " (", paste(parts, collapse = "|"), ")")
  }
  lbl <- vapply(seq_len(nrow(sil_plot)), build_label, character(1))
  dev_in <- tryCatch(grDevices::dev.size("in"), error = function(e) c(12,8))
  left_needed <- measure_text_inches(lbl, cex = labels_cex) + 0.45
  left_in <- max(0.25, min(left_needed, dev_in[1] - 3.2 - 0.8))

  arrow_center <- -0.135; arrow_half <- 0.045; arrow_shift <- 0.10
  glyph_left   <- arrow_center - arrow_half + arrow_shift
  glyph_right  <- arrow_center + arrow_half + arrow_shift
  xmin <- min(-0.55, glyph_left - 0.20); xmax <- 1.02

  has_footer <- is.character(footer_label) && nzchar(footer_label)
  par(oma = c(if (has_footer) 1.2 else 0, 0, 0, 0), family = "sans")

  # Header
  par(fig = c(0,1, 0.78,1), mai = c(0.12, left_in, 0.12, 3.2), new = FALSE, xpd = NA)
  plot.new(); plot.window(xlim = c(0,1), ylim = c(0,1))
  safe_isfin <- function(x) is.finite(x) & !is.na(x)
  if (!safe_isfin(D_overall)) {
    cc <- sil_df$carac; cc <- cc[!is.na(cc)]
    if (length(cc) > 0) { pk <- as.numeric(table(cc))/length(cc); D_overall <- 1 - sum(pk^2) }
  }
  if (!safe_isfin(Dmax_over)) {
    k <- length(unique(na.omit(sil_df$carac))); Dmax_over <- if (k >= 1) 1 - 1/k else NA_real_
  }
  if (!safe_isfin(QD_overall) && safe_isfin(Qu_overall) && safe_isfin(D_overall) && D_overall > 0) QD_overall <- Qu_overall / D_overall
  if (!safe_isfin(QDmax_over) && safe_isfin(Qu_overall) && safe_isfin(Dmax_over) && Dmax_over > 0) QDmax_over <- Qu_overall / Dmax_over

  labs1 <- c(
    paste0("D20=", f2(D_overall)),
    paste0("Q/D20=",     f2(QD_overall)),
    paste0("Qmax=1-HHI=", f2(Dmax_over)),
    paste0("Q*=Q/Qmax=",  f2(QDmax_over))
  )
  cols1 <- c("#15803d", "black", "#6b21a8", "red")
  place_row_fit(labs1, y = 0.78, cols = cols1, cex = header_cex,
                left_pad_in = 0.06, right_pad_in = 0.06, gap_in = 0.06)

  row1 <- paste0("SS=", f2(SS_overall), " | Qw=", f2(Qw_overall),
                 " | Qu=", f2(Qu_overall), " | AAC=", f2(AAC_globalv), " | AAC2=", f2(AAC_global))
  over_cex_fit <- over_cex
  suppressWarnings({
    w_in <- tryCatch(strwidth(row1, units = "inches", cex = over_cex_fit, font = 2), error = function(e) NA_real_)
    if (is.finite(w_in) && w_in > 0) {
      target_in <- max(4.0, dev_in[1] - left_in - 3.5)
      if (is.finite(target_in) && target_in > 0) {
        over_cex_fit <- min(over_cex_fit, over_cex_fit * (target_in / w_in) * 0.98)
      }
    }
  })
  text(0.5, 0.43, row1, adj = 0.5, cex = max(S(0.95), over_cex_fit), font = 2, col = "red")
  text(0.05, 0.10, "adj.C (n|edge|SS|C#)", adj = 0.8, cex = row3_cex, font = 2)
  #text(0.30, 0.10, "AAC2",  adj = 0.5, cex = row3_cex, font = 2, col = aac_col)
  #text(0.40, 0.10, "WCD",  adj = 0.0, cex = row3_cex, font = 2)
  #text(0.55, 0.10, "adj.mC",adj = 0.0, cex = row3_cex, font = 2)
  text(0.88, 0.10, "                  (SS|Qw|Qu|n)", adj = 0, cex = row3_cex, font = 2)

  # Chart
  par(fig = c(0,1, 0,0.78), mai = c(0.90, left_in, 0.25, 3.2), new = TRUE, xpd = NA)
  plot.new()
  n_bar <- nrow(sil_plot); y_pos <- if (n_bar) seq_len(n_bar) else 1
  plot.window(xlim = c(xmin, xmax), ylim = c(max(y_pos) + 1, 0))
  usr <- par("usr"); dx <- diff(usr[1:2])

  if (aac_side == "right") x_AAC <- clampU(glyph_right + gap_AAC_to_arrow_frac * dx, usr) else x_AAC <- clampU(glyph_left - gap_AAC_to_arrow_frac * dx, usr)
  main_x <- clampU(x_AAC - gap_label_to_AAC_frac * dx, usr)

  # bars
  present_cl <- sort(unique(na.omit(sil_plot$carac)))
  pal <- if (exists(".cluster_palette_map", mode = "function"))
    .cluster_palette_map(as.character(present_cl)) else
    stats::setNames(grDevices::hcl.colors(max(1, length(present_cl)), "Set3"),
                    as.character(present_cl))
  bar_cols <- unname(pal[as.character(sil_plot$carac)])
  if (n_bar) rect(0, y_pos - 0.35, sil_plot$sil_width, y_pos + 0.35, col = bar_cols, border = NA)

  # reference + axis
  abline(v = 0.70, lty = 2, col = "red", lwd = 3.2)
  axis(1, cex.axis = axis_cex)
  freq <- table(na.omit(nodes0$carac))
  C <- length(freq)
  p <- if (C) as.numeric(freq)/sum(freq) else NA
  GS <- if (C) 1 - sum(p^2) else NA_real_
  mtext("Silhouette width", side = 1, line = 2.1, cex = title_cex, font = 2)
 
 

   
 


# ensure C exists (falls back to # of unique clusters)
C <- if (exists("C")) C else length(unique(na.omit(nodes$carac)))

mtext(sprintf("(n20=%d, n=%d, v20=%d, v=%d, C#=%d, Dn(GSI:Gini-Simpson)=%.2f)",
              nrow(nodes), nrow(nodes0),
              as.integer(sum(nodes$value,  na.rm = TRUE)),
              as.integer(sum(nodes0$value, na.rm = TRUE)),
              C,  GS),
      side = 1, line = 3.0, cex = S(1.10), font = 2)




  mtext("0.7", side = 1, at = 0.70, col = "red", cex = S(1.00), font = 2, line = 0.9)

  # left labels (names + metrics), right-aligned at main_x
  build_label2 <- function(i){
    parts <- c(
      if ("value"  %in% names(sil_plot))  format(sil_plot$value[i],  trim = TRUE, scientific = FALSE) else NULL,
      if ("value2" %in% names(sil_plot))  format(sil_plot$value2[i], trim = TRUE, scientific = FALSE) else NULL,
      f2(sil_plot$sil_width[i]),
      if ("carac"  %in% names(sil_plot)) paste0("C", sil_plot$carac[i]) else NULL,
       if ("nov"  %in% names(sil_plot))  format(sil_plot$nov[i],  trim = TRUE, scientific = FALSE) else NULL
    )
    paste0(sil_plot$name[i], ifelse(is.na(sil_plot$neighborC[i]), "", paste0("#", sil_plot$neighborC[i])), " (", paste(parts, collapse="|"), ")")
  }
  lab <- vapply(seq_len(n_bar), build_label2, character(1))
  par(xpd = NA); for (i in seq_along(y_pos)) draw_mixed_right(main_x, y_pos[i], lab[i], cex = labels_cex); par(xpd = FALSE)

  # WCD arrows
  par(xpd = NA)
  for (i in seq_len(n_bar)) {
    w <- suppressWarnings(as.numeric(sil_plot$wsel[i])); lw <- map_lwd(w)
    if (!is.na(sil_plot$role[i]) && sil_plot$role[i] == "leader") {
      arrows(glyph_left,  y_pos[i], glyph_right, y_pos[i], length = 0.08, angle = 18, lwd = lw, col = "#d62728", lty = 1, code = 2)
    } else if (is.finite(w)) {
      arrows(glyph_right, y_pos[i], glyph_left,  y_pos[i], length = 0.08, angle = 18, lwd = lw, col = "#1f77b4", lty = 1, code = 2)
    } else {
      arrows(glyph_left,  y_pos[i], glyph_right, y_pos[i], length = 0.08, angle = 18, lwd = 1.3, col = "grey60", lty = 3, code = 2)
    }
  }
  par(xpd = FALSE)

  # ---------- Neighbor labels ON the bars (or outside if you prefer) ----------
  # pick text color for contrast
  txt_contrast <- function(hex) {
    rgb <- grDevices::col2rgb(hex)/255
    # relative luminance
    L <- 0.2126*rgb[1,] + 0.7152*rgb[2,] + 0.0722*rgb[3,]
    ifelse(L < 0.53, "white", "black")
  }
  nn <- if ("neighbor_name" %in% names(sil_plot)) sil_plot$neighbor_name else sil_plot$name
  if ("neighborcluster" %in% names(sil_plot)) {
    nn <- ifelse(!is.na(sil_plot$neighborcluster) & nzchar(nn), sprintf("%s@%s", nn, sil_plot$neighborcluster), nn)
  }

 # Neighbor labels: RIGHT-ALIGN at the bar tip (slightly inside)
 # Neighbor labels: LEFT-ALIGN to the right of the bar tip
 # Neighbor labels: start at the bar tip (left-aligned)
 # ── Neighbor labels: snap RIGHT EDGE to the LEFT EDGE of each SS bar ─────────
 # ── Neighbor labels: start at the RIGHT edge of each SS bar ────────────────
 # ── Neighbor labels: start at the LEFT edge of each SS bar (flow right) ──
par(xpd = NA)

# Build labels
nn <- if ("neighbor_name" %in% names(sil_plot)) sil_plot$neighbor_name else sil_plot$name
if ("neighborcluster" %in% names(sil_plot)) {
  nn <- ifelse(!is.na(sil_plot$neighborcluster) & nzchar(nn),
               sprintf("%s@%s", nn, sil_plot$neighborcluster), nn)
}

# Left edge of the bar:
# - for positive SS, bars go 0 → SS  ⇒ left edge = 0
# - for negative SS, bars go SS → 0  ⇒ left edge = SS
left_edge <- pmin(0, suppressWarnings(as.numeric(sil_plot$sil_width)))

# colored relation arrows before neighbor labels
arrow_dir <- if ("role" %in% names(sil_plot)) {
  ifelse(sil_plot$role %in% c("leader","out","source"), "out",
         ifelse(sil_plot$role %in% c("follower","in","target"), "in", "both"))
} else {
  rep("both", length(y_pos))
}
arrow_sym <- ifelse(arrow_dir == "out", "→",
                    ifelse(arrow_dir == "in", "←", "↔"))
arrow_col <- ifelse(arrow_dir == "out", "red",
                    ifelse(arrow_dir == "in", "blue", "gray50"))

x_arrow <- left_edge - 0.050 * diff(par("usr")[1:2])
x_label <- left_edge - 0.006 * diff(par("usr")[1:2])

text(x = x_arrow, y = y_pos, labels = arrow_sym, adj = c(1, 0.5),
     cex = labels_cex * 0.92, col = arrow_col, xpd = NA)
text(x = x_label, y = y_pos, labels = nn, adj = c(0, 0.5),
     cex = labels_cex * 0.88, col = "black", xpd = NA)

par(xpd = FALSE)





  # ---------------------------------------------------------------------------

  # AAC at cluster leaders
  by_cl <- split(seq_len(n_bar), factor(sil_plot$carac, levels = present_cl))
  v2_num <- suppressWarnings(as.numeric(base_for_aac))
  leader_idx <- vapply(seq_along(present_cl), function(jj){
    idxj <- by_cl[[jj]]; if (!length(idxj)) return(NA_integer_)
    lid <- if (!is.null(sil_plot$role)) idxj[sil_plot$role[idxj] == "leader"] else integer(0)
    if (length(lid)) return(lid[1])
    if (any(is.finite(v2_num[idxj])))       return(idxj[ which.max(replace(v2_num[idxj],            !is.finite(v2_num[idxj]),            -Inf)) ])
    if (any(is.finite(sil_plot$sil_width[idxj]))) return(idxj[ which.max(replace(sil_plot$sil_width[idxj], !is.finite(sil_plot$sil_width[idxj]), -Inf)) ])
    NA_integer_
  }, integer(1))
  par(xpd = NA)
  aac_by_cluster <- aac_by_cluster
  for (jj in which(is.finite(leader_idx))) {
    i <- leader_idx[jj]; clj <- present_cl[jj]
    aacv <- suppressWarnings(as.numeric(aac_by_cluster[as.character(clj)]))
    if (is.finite(aacv)) text(x_AAC, y_pos[i], sprintf("%.2f", aacv), cex = aac_cex, font = 2, col = aac_col)
  }
  par(xpd = FALSE)

  # right-side per-cluster summary (SS|Qw|Qu|n)
  present_cl_chr <- as.character(present_cl)
  ss_per <- setNames(rep(NA_real_, length(present_cl_chr)), present_cl_chr)
  qw_per <- qu_per <- ss_per
  if (is.data.frame(results) && "Cluster" %in% names(results)) {
    get_col <- function(choices, df){ nm <- names(df); idx <- match(tolower(choices), tolower(nm)); idx <- idx[!is.na(idx)]; if (length(idx)) nm[idx[1]] else NULL }
    cSS <- get_col(c("SS","Silhouette","MeanSS","AvgSS","S"), results)
    cQw <- get_col(c("Qw","Q_w","Qweighted","Qw_mean"), results)
    cQu <- get_col(c("Qu","Q_u","Qunweighted","Qu_mean"), results)
    key <- paste0("C", present_cl_chr); ri <- match(key, results$Cluster)
    if (!is.null(cSS)) ss_per[!is.na(ri)] <- suppressWarnings(as.numeric(results[[cSS]][ri[!is.na(ri)]]))
    if (!is.null(cQw)) qw_per[!is.na(ri)] <- suppressWarnings(as.numeric(results[[cQw]][ri[!is.na(ri)]]))
    if (!is.null(cQu)) qu_per[!is.na(ri)] <- suppressWarnings(as.numeric(results[[cQu]][ri[!is.na(ri)]]))
  }
  miss_ss <- !is.finite(ss_per)
  if (any(miss_ss)) for (cc in present_cl_chr[miss_ss]) ss_per[as.character(cc)] <- mean(sil_df$sil_width[sil_df$carac == as.integer(cc)], na.rm = TRUE)

  ### n_full <- setNames(vapply(present_cl_chr, function(cc) sum(sil_df$carac == as.integer(cc), na.rm = TRUE), integer(1)), present_cl_chr)
n_full <- setNames(
  vapply(
    present_cl_chr,
    function(cc) sum(sil_df$carac == as.integer(cc), na.rm = TRUE),
    integer(1)
  ),
  present_cl_chr
)



by_rows <- split(seq_len(n_bar), factor(sil_plot$carac, levels = as.integer(present_cl_chr)))
  mid_y <- vapply(by_rows, function(ix) mean(y_pos[ix], na.rm = TRUE), numeric(1))

  cexs <- S(1.20)
  width_in <- function(txt) strwidth(txt, units = "inches", cex = cexs)
  make_str <- function(cc){
    aacv <- suppressWarnings(as.numeric(aac_by_cluster[as.character(cc)]))
    list(
      cl  = sprintf("C%s", cc),
      aac = if (is.finite(aacv)) sprintf("AAC=%.2f", aacv) else "AAC=0.00",
      ss  = sprintf("|SS=%s", f2(ss_per[cc])),
      qw  = if (is.finite(qw_per[cc])) sprintf("|%.2f", qw_per[cc]) else "|0.00",
      qu  = if (is.finite(qu_per[cc])) sprintf("|%.2f", qu_per[cc]) else "|0.00",
      n   = sprintf("|n=%d", n_full[cc]))
  }
  all_str <- lapply(present_cl_chr, make_str)
  max_w <- list(
    cl  = max(vapply(all_str, function(s) width_in(s$cl),  numeric(1))),
    aac = max(vapply(all_str, function(s) width_in(s$aac), numeric(1))),
    ss  = max(vapply(all_str, function(s) width_in(s$ss),  numeric(1))),
    qw  = max(vapply(all_str, function(s) width_in(s$qw),  numeric(1))),
    qu  = max(vapply(all_str, function(s) width_in(s$qu),  numeric(1))),
    n   = max(vapply(all_str, function(s) width_in(s$n),   numeric(1)))
  )
  gap_in <- 0.10
  right_edge_in <- grconvertX(par("usr")[2], "user", "inches") + par("mai")[4] - 0.06
  x_n_in  <- right_edge_in
  x_qu_in <- x_n_in  - max_w$n   - gap_in
  x_qw_in <- x_qu_in - max_w$qu  - gap_in
  x_ss_in <- x_qw_in - max_w$qw  - gap_in
  x_n  <- grconvertX(x_n_in,  "inches", "user")
  x_Qu <- grconvertX(x_qu_in, "inches", "user")
  x_Qw <- grconvertX(x_qw_in, "inches", "user")
  x_SS <- grconvertX(x_ss_in, "inches", "user")

  # place cluster number and AAC into the space between cluster-number area and SS bars
  x_bar_left <- 0
  xr <- diff(par("usr")[1:2])
  x_CL  <- x_bar_left - 0.22 * xr
  x_AAC <- x_bar_left - 0.08 * xr

  par(xpd = NA)
  for (ii in seq_along(present_cl_chr)) {
    cc <- present_cl_chr[ii]; yy <- mid_y[ii]; s <- make_str(cc)
    text(x_CL,  yy, s$cl,  adj = c(1, 0.5), cex = cexs, font = 2, col = "black")
    if (show_cluster_aac)
      text(x_AAC, yy, s$aac, adj = c(1, 0.5), cex = cexs, font = 2, col = aac_col)
    text(x_SS,  yy, s$ss,  adj = c(1, 0.5), cex = cexs, font = 2, col = "red")
    text(x_Qw,  yy, s$qw,  adj = c(1, 0.5), cex = cexs, font = 2, col = "red")
    text(x_Qu,  yy, s$qu,  adj = c(1, 0.5), cex = cexs, font = 2, col = "blue")
    text(x_n,   yy, s$n,   adj = c(1, 0.5), cex = cexs, font = 2, col = "red")
  }
  par(xpd = FALSE)

  if (has_footer) mtext(footer_label, side = 1, outer = TRUE, line = 0.5, adj = footer_adj, cex = footer_cex, col = footer_col, font = 2)

  invisible(TRUE)
}

set.seed(123)

# -----------------------------
# Demo data
# -----------------------------
default_nodes_txt <- "name,value,value2,carac
Taipei Medical University,118,39,2
National Taiwan University,92,40,1
National Cheng Kung University,50,15,4
NTU Hospital,40,22,1
Yang Ming Chiao Tung University,39,22,3
Chang Gung University,31,14,6
Yang Ming University,29,15,2
Chiao Tung University,28,11,4
Taiwan Tech,25,11,1
Chi Mei Hospital,24,15,4
National Health Research Institutes,22,11,1
I-Shou University,20,19,4
Taipei Veterans Hospital,20,14,3
Taichung Veterans Hospital,17,11,5
China Medical University,17,8,5
Chung Cheng University,16,14,5
Chang Gung Hospital,16,10,6
National Central University,15,9,3
Fu Jen University,14,11,1
Taipei Nursing University,12,9,2"

default_edges_txt <- "Leader,follower,WCD
National Taiwan University,NTU Hospital,6.404
Chang Gung University,Chang Gung Hospital,4.3914
Yang Ming Chiao Tung University,Taipei Veterans Hospital,3.3822
National Cheng Kung University,Chi Mei Hospital,3.3715
National Taiwan University,National Health Research Institutes,2.364
Taipei Medical University,Yang Ming University,2.3339
Chung Cheng University,China Medical University,2.2914
Chung Cheng University,Taichung Veterans Hospital,2.2814
National Health Research Institutes,Fu Jen University,2.2711
National Taiwan University,Taipei Medical University,1.254
National Taiwan University,Taiwan Tech,1.244
Taipei Medical University,Taipei Nursing University,1.2039
Yang Ming Chiao Tung University,National Central University,1.1422
I-Shou University,Chung Cheng University,1.1319
I-Shou University,National Cheng Kung University,1.1219
Chi Mei Hospital,Chiao Tung University,1.1115"

# -----------------------------
# Helpers
# -----------------------------
read_table_flexible_text <- function(txt) {
  txt <- paste(txt, collapse = "\n")
  txt <- trimws(txt)
  shiny::validate(shiny::need(nzchar(txt), "Input text is empty."))
  df <- suppressWarnings(tryCatch(
    readr::read_delim(I(txt), delim = NULL, col_names = FALSE, trim_ws = TRUE,
                      show_col_types = FALSE, progress = FALSE),
    error = function(e) NULL
  ))
  if (is.null(df) || ncol(df) < 2) {
    df <- suppressWarnings(readr::read_table(I(txt), col_names = FALSE, trim_ws = TRUE,
                                             show_col_types = FALSE, progress = FALSE))
  }
  as.data.frame(df, stringsAsFactors = FALSE)
}

read_table_flexible_file <- function(path) {
  txt <- paste(readr::read_lines(path), collapse = "\n")
  read_table_flexible_text(txt)
}

# Decode uploads before CSV parsing: Windows R may silently drop CP950 rows.
read_uploaded_text <- function(path) {
  bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  if (!length(bytes)) stop("The uploaded file is empty.")
  raw_text <- rawToChar(bytes)
  for (enc in c("UTF-8", "CP950", "Big5")) {
    txt <- suppressWarnings(iconv(raw_text, from = enc, to = "UTF-8",
                                  sub = NA_character_))
    if (!is.na(txt)) return(sub("^\ufeff", "", txt))
  }
  stop("Upload a UTF-8 or CP950/Big5 text file.")
}

read_coword_file <- function(path, max_terms = 30L, original_name = "") {
  txt <- read_uploaded_text(path)
  # TaipeiMRT.R stores its pair list as a quoted value; extract data only.
  if (grepl("\\.R$", original_name, ignore.case = TRUE) ||
      grepl("coword_text\\s*<-\\s*'", txt, perl = TRUE)) {
    match <- regexec("(?s)coword_text\\s*<-\\s*'([^']*)'", txt, perl = TRUE)
    content <- regmatches(txt, match)[[1L]]
    if (length(content) < 2L)
      stop("The R file has no quoted coword_text pair list.")
    lines <- trimws(strsplit(content[2L], "\n", fixed = TRUE)[[1L]])
    lines <- lines[nzchar(lines) & !grepl("^#", lines)]
    if (length(lines) && grepl("^follower[[:space:],]+leader", lines[1L], ignore.case = TRUE))
      lines <- lines[-1L]
    parts <- strsplit(lines, "[,[:space:]]+", perl = TRUE)
    if (!length(parts) || any(!lengths(parts) %in% c(2L, 3L)))
      stop("Each coword_text row needs follower leader [WCD].")
    raw <- data.frame(A1 = vapply(parts, `[[`, character(1), 1L),
                      A2 = vapply(parts, `[[`, character(1), 2L),
                      WCD = vapply(parts, function(p) if (length(p) == 3L) p[3L] else "1", character(1)),
                      stringsAsFactors = FALSE)
  } else {
    raw <- utils::read.csv(text = txt, header = TRUE, check.names = FALSE,
                           colClasses = "character", na.strings = c("", "NA"),
                           stringsAsFactors = FALSE)
  }
  if (!nrow(raw) || !ncol(raw)) stop("The keyword CSV has no records or columns.")
  headers <- tolower(gsub("[^[:alnum:]]", "", names(raw)))
  pair_file <- (ncol(raw) == 2L && identical(headers, c("a1", "a2"))) ||
    (ncol(raw) == 3L && identical(headers, c("a1", "a2", "wcd"))) ||
    all(c("leader", "follower") %in% headers)
  if (pair_file) {
    leader_col <- match("leader", headers)
    follower_col <- match("follower", headers)
    if (is.na(leader_col)) { leader_col <- 2L; follower_col <- 1L }
    weight_col <- match("wcd", headers)
    leader <- trimws(as.character(raw[[leader_col]]))
    follower <- trimws(as.character(raw[[follower_col]]))
    weight <- if (!is.na(weight_col)) suppressWarnings(as.numeric(raw[[weight_col]])) else rep(1, nrow(raw))
    valid <- !is.na(leader) & !is.na(follower) & nzchar(leader) & nzchar(follower) &
      leader != follower & is.finite(weight) & weight > 0
    if (!any(valid)) stop("The station-pair file has no valid links.")
    pairs <- data.frame(Leader = leader[valid], follower = follower[valid],
                        WCD = weight[valid], stringsAsFactors = FALSE)
    pairs <- stats::aggregate(WCD ~ Leader + follower, pairs, sum)
    station_strength <- tapply(c(pairs$WCD, pairs$WCD),
                               c(pairs$Leader, pairs$follower), sum)
    selected <- names(station_strength)[order(-station_strength, names(station_strength))]
    selected <- head(selected, max(2L, as.integer(max_terms)))
    edges <- pairs[pairs$Leader %in% selected & pairs$follower %in% selected, , drop = FALSE]
    if (!nrow(edges)) stop("No station links remain among the selected nodes; increase the node limit.")
    degree <- table(c(edges$Leader, edges$follower))
    nodes <- data.frame(name = selected, value = as.numeric(station_strength[selected]),
                        value2 = as.integer(degree[selected]), carac = NA_integer_,
                        stringsAsFactors = FALSE)
    nodes$value2[is.na(nodes$value2)] <- 0L
    return(list(nodes = nodes, edges = edges))
  }
  # Row-wise keyword data: count a keyword and pair once per record.
  rows <- lapply(seq_len(nrow(raw)), function(i) {
    terms <- trimws(as.character(unlist(raw[i, ], use.names = FALSE)))
    unique(terms[!is.na(terms) & nzchar(terms)])
  })
  rows <- Filter(length, rows)
  if (!length(rows)) stop("The keyword CSV has no nonempty keywords.")
  freq <- table(unlist(rows, use.names = FALSE))
  ranked <- names(freq)[order(-as.integer(freq), names(freq))]
  limit <- min(length(ranked), max(2L, as.integer(max_terms)))
  selected <- ranked[seq_len(limit)]
  pairs <- lapply(rows, function(terms) {
    terms <- sort(intersect(terms, selected))
    if (length(terms) < 2L) return(NULL)
    t(utils::combn(terms, 2L))
  })
  pairs <- Filter(Negate(is.null), pairs)
  if (!length(pairs)) stop("No selected keywords co-occur in a record; increase the keyword limit.")
  pairs <- do.call(rbind, pairs)
  edges <- stats::aggregate(rep.int(1L, nrow(pairs)),
                            by = list(Leader = pairs[, 1], follower = pairs[, 2]),
                            FUN = sum)
  names(edges)[3] <- "WCD"
  edges <- edges[order(-edges$WCD, edges$Leader, edges$follower), , drop = FALSE]
  degree <- table(c(edges$Leader, edges$follower))
  nodes <- data.frame(name = selected, value = as.integer(freq[selected]),
                      value2 = as.integer(degree[selected]), carac = NA_integer_,
                      stringsAsFactors = FALSE)
  nodes$value2[is.na(nodes$value2)] <- 0L
  list(nodes = nodes, edges = edges)
}

# Each nonempty CSV row is an article; each cell is one complete keyword phrase.
read_lda_keyword_rows <- function(path, original_name = "") {
  if (grepl("\\.R$", original_name, ignore.case = TRUE))
    stop("Run LDA needs a keyword-row CSV, not an R station-pair file.")
  raw <- utils::read.csv(text = read_uploaded_text(path), header = TRUE,
                         check.names = FALSE, colClasses = "character",
                         na.strings = c("", "NA"), stringsAsFactors = FALSE)
  if (!nrow(raw) || !ncol(raw)) stop("The keyword CSV has no records or columns.")
  headers <- tolower(gsub("[^[:alnum:]]", "", names(raw)))
  if ((ncol(raw) == 2L && identical(headers, c("a1", "a2"))) ||
      (ncol(raw) == 3L && identical(headers, c("a1", "a2", "wcd"))) ||
      all(c("leader", "follower") %in% headers))
    stop("Station-pair links are not article records. Upload a keyword-row CSV to run LDA.")
  terms <- lapply(seq_len(nrow(raw)), function(i) {
    x <- trimws(as.character(unlist(raw[i, ], use.names = FALSE)))
    unique(x[!is.na(x) & nzchar(x)])
  })
  keep <- which(lengths(terms) > 0L)
  if (length(keep) < 3L) stop("LDA needs at least three nonempty article rows.")
  terms <- terms[keep]
  if (length(unique(unlist(terms, use.names = FALSE))) < 3L)
    stop("LDA needs at least three distinct keywords.")
  list(terms = terms, row_number = keep)
}

lda_umass_coherence <- function(model, dtm, top_n = 5L) {
  top <- topicmodels::terms(model, min(top_n, ncol(dtm)))
  if (is.null(dim(top))) top <- matrix(top, ncol = 1L)
  scores <- vapply(seq_len(ncol(top)), function(topic) {
    term_index <- match(top[, topic], colnames(dtm))
    if (anyNA(term_index) || length(term_index) < 2L) return(NA_real_)
    present <- as.matrix(dtm[, term_index, drop = FALSE]) > 0
    pairs <- numeric()
    for (m in 2:length(term_index)) for (l in seq_len(m - 1L)) {
      count <- sum(present[, l])
      if (count > 0L)
        pairs <- c(pairs, log((sum(present[, l] & present[, m]) + 1) / count))
    }
    if (length(pairs)) mean(pairs) else NA_real_
  }, numeric(1))
  if (all(is.na(scores))) NA_real_ else mean(scores, na.rm = TRUE)
}

assign_taaa_articles <- function(terms, phrase_topic, phrase_frequency, topic_count) {
  vote_result <- lapply(terms, function(phrases) {
    phrase_ids <- unname(phrase_topic[phrases])
    votes <- tabulate(phrase_ids, nbins = topic_count)
    tied <- which(votes == max(votes))
    if (length(tied) > 1L) {
      frequency_votes <- vapply(tied, function(topic)
        sum(as.numeric(phrase_frequency[phrases[phrase_ids == topic]])),
        numeric(1))
      tied <- tied[frequency_votes == max(frequency_votes)]
    }
    c(topic = tied[1L], votes = max(votes))
  })
  list(topic = as.integer(vapply(vote_result, `[[`, numeric(1), "topic")),
       votes = as.integer(vapply(vote_result, `[[`, numeric(1), "votes")))
}

fit_keyword_row_lda <- function(rows, repeats = 3L, max_topics = 6L) {
  packages <- c("tm", "topicmodels", "slam")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Run LDA requires R packages: ", paste(missing, collapse = ", "), ".")
  terms <- rows$terms
  tokens <- unlist(terms, use.names = FALSE)
  vocabulary <- sort(unique(tokens))
  triplet <- slam::simple_triplet_matrix(
    i = rep(seq_along(terms), lengths(terms)),
    j = match(tokens, vocabulary), v = rep(1L, length(tokens)),
    nrow = length(terms), ncol = length(vocabulary),
    dimnames = list(as.character(rows$row_number), vocabulary))
  dtm <- tm::as.DocumentTermMatrix(triplet, weighting = tm::weightTf)
  max_k <- min(as.integer(max_topics), nrow(dtm) - 1L, ncol(dtm) - 1L)
  if (max_k < 2L) stop("There are not enough article rows or keywords for LDA.")
  grid <- expand.grid(k = seq.int(2L, max_k), repeat_id = seq_len(repeats))
  grid$coherence <- NA_real_
  models <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    fit <- tryCatch(topicmodels::LDA(dtm, k = grid$k[i], method = "Gibbs",
      control = list(seed = 2026L + i, alpha = .5, delta = .1,
                     burnin = 500L, iter = 2000L, thin = 100L)),
      error = function(e) NULL)
    if (is.null(fit)) next
    models[[i]] <- fit
    grid$coherence[i] <- lda_umass_coherence(fit, dtm)
  }
  if (!any(is.finite(grid$coherence)))
    stop("LDA could not produce a finite topic coherence score.")
  scores <- stats::aggregate(coherence ~ k, grid[is.finite(grid$coherence), ], mean)
  scores <- scores[order(-scores$coherence, scores$k), , drop = FALSE]
  names(scores)[names(scores) == "coherence"] <- "MeanCoherence"
  scores$SuccessfulRuns <- as.integer(table(grid$k[is.finite(grid$coherence)])[as.character(scores$k)])
  scores$Selected <- scores$k == scores$k[1L]
  candidates <- which(grid$k == scores$k[1L] & is.finite(grid$coherence))
  best <- candidates[which.max(grid$coherence[candidates])]
  model <- models[[best]]
  posterior <- topicmodels::posterior(model)
  top <- topicmodels::terms(model, min(5L, ncol(dtm)))
  if (is.null(dim(top))) top <- matrix(top, ncol = ncol(posterior$topics))
  term_prob <- posterior$terms
  # TAAA assigns each phrase to its highest-probability LDA topic, then gives
  # each article the topic with the most of its phrases. Corpus frequency
  # settles vote ties, matching WoS3's phrase-to-article rule.
  phrase_topic <- stats::setNames(max.col(t(term_prob), ties.method = "first"),
                                  colnames(term_prob))
  phrase_frequency <- table(tokens)
  taaa <- assign_taaa_articles(terms, phrase_topic, phrase_frequency,
                               nrow(term_prob))
  assigned <- taaa$topic
  votes <- taaa$votes
  topic_labels <- vapply(seq_len(nrow(term_prob)), function(topic) {
    phrases <- names(phrase_topic)[phrase_topic == topic]
    if (!length(phrases)) return(top[1L, topic])
    phrases[order(-as.numeric(phrase_frequency[phrases]), phrases)][1L]
  }, character(1))
  topics <- data.frame(Topic = paste0("Topic_", seq_len(ncol(posterior$topics))),
                       Label = topic_labels,
                       TopTerms = apply(top, 2L, paste, collapse = ", "),
                       Articles = tabulate(assigned, nbins = ncol(posterior$topics)),
                       stringsAsFactors = FALSE)
  phrases <- data.frame(Phrase = names(phrase_topic),
                        Topic = topics$Topic[phrase_topic],
                        TopicLabel = topics$Label[phrase_topic],
                        Probability = round(term_prob[cbind(phrase_topic,
                                                          seq_along(phrase_topic))], 3),
                        Occurrences = as.integer(phrase_frequency[names(phrase_topic)]),
                        stringsAsFactors = FALSE)
  phrases <- phrases[order(match(phrases$Topic, topics$Topic),
                           -phrases$Probability, -phrases$Occurrences,
                           phrases$Phrase), , drop = FALSE]
  topic_phrases <- topics[, c("Topic", "Label", "TopTerms"), drop = FALSE]
  topic_phrases$Phrases <- tabulate(phrase_topic, nbins = nrow(topics))
  articles <- data.frame(Row = rows$row_number,
                         Article = paste("Article", rows$row_number),
                         Topic = topics$Topic[assigned],
                         Label = topics$Label[assigned],
                         Votes = votes,
                         Probability = round(posterior$topics[cbind(seq_along(assigned), assigned)], 3),
                         Keywords = lengths(terms), stringsAsFactors = FALSE)
  list(topics = topics, topic_phrases = topic_phrases,
       phrases = phrases, articles = articles, terms = terms,
       selected_k = grid$k[best], coherence = scores$MeanCoherence[1L],
       selected_run_coherence = grid$coherence[best],
       coherence_scores = scores,
       coherence_runs = grid[, c("k", "repeat_id", "coherence")])
}

fit_keyword_row_flca <- function(rows) {
  terms <- rows$terms
  phrase_frequency <- table(unlist(terms, use.names = FALSE))
  vocabulary <- names(phrase_frequency)
  pair_rows <- lapply(terms, function(phrases) {
    if (length(phrases) < 2L) return(NULL)
    t(utils::combn(sort(phrases), 2L))
  })
  pair_rows <- Filter(Negate(is.null), pair_rows)
  edges <- data.frame(Leader = character(), follower = character(),
                      WCD = numeric(), stringsAsFactors = FALSE)
  if (length(pair_rows)) {
    pairs <- do.call(rbind, pair_rows)
    edges <- stats::aggregate(rep.int(1L, nrow(pairs)),
      by = list(Leader = pairs[, 1L], follower = pairs[, 2L]), FUN = sum)
    names(edges)[3L] <- "WCD"
  }
  nodes <- data.frame(name = vocabulary,
                      value = as.numeric(phrase_frequency[vocabulary]),
                      stringsAsFactors = FALSE)
  reduced <- choose_flca_parent_edges(nodes, edges)
  graph <- igraph::graph_from_data_frame(reduced, directed = FALSE,
                                         vertices = nodes)
  igraph::E(graph)$weight <- igraph::E(graph)$WCD
  membership <- get_flca_labels_on_graph(graph)
  names(membership) <- igraph::V(graph)$name
  raw_ids <- unique(membership)
  leaders <- vapply(raw_ids, function(id) {
    candidates <- which(membership == id)
    candidates[order(-nodes$value[match(names(membership)[candidates], nodes$name)],
                     names(membership)[candidates])][1L]
  }, integer(1))
  ordered_ids <- raw_ids[order(-nodes$value[match(names(membership)[leaders], nodes$name)],
                               names(membership)[leaders])]
  phrase_topic <- stats::setNames(match(membership[vocabulary], ordered_ids),
                                  vocabulary)
  topic_ids <- paste0("C", seq_along(ordered_ids))
  topic_labels <- names(membership)[leaders[match(ordered_ids, raw_ids)]]
  taaa <- assign_taaa_articles(terms, phrase_topic, phrase_frequency,
                               length(topic_ids))
  top_terms <- vapply(seq_along(topic_ids), function(topic) {
    members <- vocabulary[phrase_topic == topic]
    members <- members[order(-as.numeric(phrase_frequency[members]), members)]
    paste(head(members, 5L), collapse = ", ")
  }, character(1))
  topics <- data.frame(Topic = topic_ids, Label = topic_labels,
                       TopTerms = top_terms,
                       Articles = tabulate(taaa$topic, nbins = length(topic_ids)),
                       stringsAsFactors = FALSE)
  phrases <- data.frame(Phrase = vocabulary,
                        Topic = topic_ids[phrase_topic],
                        TopicLabel = topic_labels[phrase_topic],
                        Occurrences = as.integer(phrase_frequency[vocabulary]),
                        stringsAsFactors = FALSE)
  phrases <- phrases[order(phrase_topic, -phrases$Occurrences, phrases$Phrase),
                     , drop = FALSE]
  topic_phrases <- topics
  topic_phrases$Phrases <- tabulate(phrase_topic, nbins = nrow(topics))
  articles <- data.frame(Row = rows$row_number,
                         Article = paste("Article", rows$row_number),
                         Topic = topic_ids[taaa$topic],
                         Label = topic_labels[taaa$topic],
                         Votes = taaa$votes, Keywords = lengths(terms),
                         stringsAsFactors = FALSE)
  list(topics = topics, topic_phrases = topic_phrases,
       phrases = phrases, articles = articles, terms = terms,
       edges = edges, reduced_edges = reduced)
}

lda_phrase_tree <- function(lda, max_phrases = 23L) {
  phrase_rows <- lda$phrases
  row_index <- rep(seq_along(lda$terms), lengths(lda$terms))
  incidence <- split(row_index, unlist(lda$terms, use.names = FALSE))
  phrase_data <- data.frame(
    Row = seq_len(nrow(phrase_rows)), Article = phrase_rows$Phrase,
    Topic = phrase_rows$Topic, Keywords = phrase_rows$Occurrences,
    stringsAsFactors = FALSE)
  phrase_terms <- lapply(phrase_rows$Phrase, function(phrase)
    unique(incidence[[phrase]]))
  tree <- lda_article_tree(list(articles = phrase_data,
                                topics = lda$topics, terms = phrase_terms),
                           max_articles = max_phrases)
  tree$kind <- "phrase"
  tree
}

lda_article_tree <- function(lda, max_articles = 23L) {
  articles <- lda$articles
  topic_order <- lda$topics$Topic[lda$topics$Topic %in% articles$Topic]
  pools <- lapply(topic_order, function(topic) {
    ii <- which(articles$Topic == topic)
    ii[order(-articles$Keywords[ii], articles$Row[ii])]
  })
  chosen <- integer()
  target <- min(as.integer(max_articles), nrow(articles))
  for (rank in seq_len(max(lengths(pools)))) {
    for (pool in pools) {
      if (length(pool) >= rank && length(chosen) < target)
        chosen <- c(chosen, pool[rank])
    }
    if (length(chosen) >= target) break
  }
  chosen <- chosen[order(match(articles$Topic[chosen], topic_order),
                         -articles$Keywords[chosen], articles$Row[chosen])]
  selected <- articles[chosen, , drop = FALSE]
  terms <- lda$terms[chosen]
  parent <- rep(NA_integer_, length(chosen))
  weight <- numeric(length(chosen))
  depth <- integer(length(chosen))
  for (i in seq_along(chosen)) {
    prior <- which(seq_along(chosen) < i & selected$Topic == selected$Topic[i] &
                     selected$Keywords >= selected$Keywords[i])
    if (!length(prior)) next
    shared <- vapply(prior, function(j) length(intersect(terms[[i]], terms[[j]])), integer(1))
    if (!any(shared > 0L)) next
    best <- prior[order(-shared, -selected$Keywords[prior], selected$Row[prior])[1L]]
    parent[i] <- best
    weight[i] <- length(intersect(terms[[i]], terms[[best]]))
    depth[i] <- depth[best] + 1L
  }
  list(selected = selected, terms = terms, parent = parent,
       weight = weight, depth = depth)
}

plot_lda_article_tree <- function(tree, topics, font_scale = 1) {
  if (length(font_scale) != 1L || !is.finite(font_scale)) font_scale <- 1
  articles <- tree$selected
  n <- nrow(articles)
  if (!n) { plot.new(); text(.5, .5, "No LDA articles"); return(invisible()) }
  topic_ids <- unique(articles$Topic)
  group <- match(articles$Topic, topic_ids)
  y <- rev(seq_len(n)) * 1.6 + (length(topic_ids) - group) * .8
  node_x <- 4.2
  guide_x <- .55
  max_depth <- max(1L, max(tree$depth))
  branch_x <- function(d) 1.25 + 2.3 * d / max_depth
  colors <- cluster_colors(match(articles$Topic, topics$Topic))
  phrase_tree <- identical(tree$kind, "phrase")
  if (phrase_tree) {
    names <- paste0(articles$Article, " (", articles$Keywords, " articles)")
  } else {
    first_term <- vapply(tree$terms, function(x) if (length(x)) x[1L] else "", character(1))
    names <- paste0(articles$Article, ": ", first_term,
                    " (", articles$Keywords, " terms)")
  }
  names <- vapply(names, function(x) paste(strwrap(x, width = 47L), collapse = "\n"), character(1))
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(2.5, 1, 4.5, 1), xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(xlim = c(0, 16), ylim = c(0, max(y) + 2.3), xaxs = "i", yaxs = "i")
  if (length(topic_ids) > 1L)
    segments(guide_x, min(y[is.na(tree$parent)]), guide_x,
             max(y[is.na(tree$parent)]), lty = 2, col = "#B8BEC8", lwd = 1.3)
  for (i in seq_len(n)) {
    if (is.na(tree$parent[i])) {
      segments(guide_x, y[i], node_x, y[i], col = "#C91F2E", lwd = 2.4)
    } else {
      bx <- branch_x(tree$depth[tree$parent[i]])
      segments(bx, y[tree$parent[i]], bx, y[i], col = "#8B939F", lwd = 1.5)
      segments(bx, y[i], node_x, y[i], col = "#8B939F", lwd = 1.5)
      text(bx + .12, y[i] + .28, labels = tree$weight[i],
           adj = 0, cex = .7 * font_scale, col = "black")
    }
  }
  points(rep(node_x, n), y, pch = 21, bg = colors, col = "#475569",
         cex = 1.4 + .75 * sqrt(articles$Keywords / max(articles$Keywords)), lwd = 1)
  text(node_x + .35, y, labels = names, adj = c(0, .5),
       cex = .86 * font_scale, font = 2, col = "black")
  starts <- which(!duplicated(articles$Topic))
  label <- topics$Label[match(articles$Topic[starts], topics$Topic)]
  text(guide_x, y[starts] + .8,
       labels = paste0(sub("Topic_", "T", articles$Topic[starts]), " | ", label),
       adj = c(0, 0), cex = .8 * font_scale, font = 2,
       col = "black")
  method <- if (identical(tree$method, "FLCA")) "FLCA" else "LDA"
  title(main = if (phrase_tree)
          sprintf("%s phrase-topic dendrogram of %d phrases", method, n) else
          sprintf("%s-type TAAA article-topic dendrogram of %d rows", method, n),
        line = 2.7, cex.main = 1.25 * font_scale)
  mtext(if (phrase_tree)
          sprintf("Bubbles are phrases; numbers show co-occurring articles; red lines mark %s topic roots", method) else
          "Bubbles are articles; numbers show shared keywords; red lines mark TAAA topic roots",
        side = 1, line = 1, cex = .72 * font_scale, col = "black")
}

# Row names are nodes; numeric columns are matched observations for Lin's CCC.
read_value_matrix_csv <- function(path) {
  utf8_text <- read_uploaded_text(path)
  utils::read.csv(text = utf8_text, header = TRUE, check.names = FALSE,
                  stringsAsFactors = FALSE)
}

read_ccc_file <- function(path, max_nodes = 20L, gene_group = NULL) {
  raw <- read_value_matrix_csv(path)
  if (nrow(raw) < 2L || ncol(raw) < 3L)
    stop("Lin's CCC needs at least two named rows and two observation columns.")
  gene_file <- identical(names(raw)[1:3], c("Gene", "logFC", "log10P"))
  if (gene_file) {
    if (ncol(raw) < 9L) stop("Gene cluster CSV needs observation columns and four trailing summary columns.")
    groups <- sort(unique(suppressWarnings(as.numeric(raw$log10P))))
    groups <- groups[is.finite(groups)]
    if (!length(groups)) stop("Gene cluster CSV has no valid log10P group.")
    group <- if (is.null(gene_group) || !nzchar(as.character(gene_group))) groups[1L] else as.numeric(gene_group)
    if (!is.finite(group) || !(group %in% groups)) stop("Select an available log10P group.")
    raw <- raw[which(suppressWarnings(as.numeric(raw$log10P)) == group), , drop = FALSE]
    observation_columns <- names(raw)[seq.int(4L, ncol(raw) - 4L)]
  } else {
    observation_columns <- names(raw)[-1L]
    observation_columns <- observation_columns[!grepl("^profile$", trimws(observation_columns), ignore.case = TRUE)]
  }
  if (length(observation_columns) < 2L) stop("At least two numeric observation columns are required.")
  labels <- trimws(as.character(raw[[1L]]))
  keep <- !is.na(labels) & nzchar(labels)
  raw <- raw[keep, , drop = FALSE]
  labels <- labels[keep]
  if (length(labels) < 2L || anyDuplicated(labels))
    stop("At least two unique, nonempty node names are required.")
  x <- as.matrix(data.frame(lapply(raw[observation_columns], function(z)
    suppressWarnings(as.numeric(z))), check.names = FALSE))
  invalid <- which(!is.finite(x), arr.ind = TRUE)
  if (nrow(invalid))
    stop("Missing or nonnumeric observation in ", observation_columns[invalid[1L, 2L]],
         " for ", labels[invalid[1L, 1L]], ".")
  rownames(x) <- labels
  rank <- order(-rowMeans(x), labels)
  keep <- head(rank, max(2L, as.integer(max_nodes)))
  x <- x[keep, , drop = FALSE]
  labels <- labels[keep]
  values <- rowMeans(x)
  pairs <- utils::combn(seq_along(labels), 2L)
  ccc <- apply(pairs, 2L, function(ij) {
    a <- x[ij[1L], ]; b <- x[ij[2L], ]
    ma <- mean(a); mb <- mean(b)
    den <- mean((a - ma)^2) + mean((b - mb)^2) + (ma - mb)^2
    if (den <= 0) return(NA_real_)
    2 * mean((a - ma) * (b - mb)) / den
  })
  valid <- is.finite(ccc)
  if (!any(valid)) stop("No finite Lin's CCC values were found among the selected nodes.")
  # Keep nonpositive concordance pairs as visible, minimal-strength links.
  ccc[valid & ccc <= 0] <- 0.001
  i <- pairs[1L, valid]; j <- pairs[2L, valid]
  edges <- data.frame(Leader = labels[i], follower = labels[j], WCD = ccc[valid],
                      stringsAsFactors = FALSE)
  nodes <- data.frame(name = labels, value = values, value2 = values,
                      carac = NA_integer_, stringsAsFactors = FALSE)
  list(nodes = nodes, edges = edges, gene_group = if (gene_file) group else NULL)
}

effect_summary <- function(nodes, kind = c("count", "value")) {
  kind <- match.arg(kind)
  values <- sort(suppressWarnings(as.numeric(nodes$value)), decreasing = TRUE)
  values <- values[is.finite(values)]
  if (length(values) < 3L) return("Effect size unavailable: at least three node values are needed.")
  category <- function(x, breaks) {
    if (x >= breaks[3L]) "large" else if (x >= breaks[2L]) "medium" else
      if (x >= breaks[1L]) "small" else "trivial"
  }
  if (kind == "value") {
    spread <- stats::sd(head(values, 20L))
    if (!is.finite(spread) || spread <= 0) return("Cohen's d unavailable: node values have zero spread.")
    d <- (values[1L] - values[2L]) / spread
    odds_ratio <- exp(d * pi / sqrt(3))
    return(sprintf("Value effect: Cohen's d = %.3f (%s; cutoffs 0.20/0.50/0.89); equivalent odds ratio = %.3f [exp(d × pi / sqrt(3))].",
                   d, category(d, c(.20, .50, .89)), odds_ratio))
  }
  if (any(values[1:3] <= 0)) return("Count effect unavailable: the top three node values must be positive.")
  odds_ratio <- (values[1L] / values[2L]) / (values[2L] / values[3L])
  aac <- odds_ratio / (1 + odds_ratio)
  equivalent_d <- log(odds_ratio) * sqrt(3) / pi
  sprintf("Count effect: AAC = %.3f (%s; cutoffs 0.60/0.70/0.80); odds ratio = %.3f; equivalent d = %.3f.",
          aac, category(aac, c(.60, .70, .80)), odds_ratio, equivalent_d)
}

canon <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[[:space:]_\\.-]+", "", x)
  x <- gsub("[^[:alnum:]]", "", x)
  x
}

looks_like_header <- function(row, type = c("edges", "nodes")) {
  type <- match.arg(type)
  cc <- canon(unlist(row, use.names = FALSE))
  if (type == "edges") {
    any(cc %in% c("leader", "from", "source", "node1", "sender", "u", "a")) &&
      any(cc %in% c("follower", "follow", "to", "target", "node2", "receiver", "v", "b"))
  } else {
    any(cc %in% c("name", "node", "term", "label", "institution", "author", "keyword", "id"))
  }
}

apply_header_if_present <- function(df, type = c("edges", "nodes")) {
  type <- match.arg(type)
  if (nrow(df) > 0 && looks_like_header(df[1, , drop = FALSE], type = type)) {
    nm <- make.names(as.character(unlist(df[1, ], use.names = FALSE)), unique = TRUE)
    df <- df[-1, , drop = FALSE]
    names(df) <- nm
  } else {
    names(df) <- paste0("V", seq_len(ncol(df)))
  }
  df
}

first_matching_col <- function(nms, candidates) {
  cn <- canon(nms)
  hit <- match(candidates, cn, nomatch = 0)
  if (any(hit > 0)) return(nms[hit[hit > 0][1]])
  NA_character_
}

clean_edges <- function(edges) {
  edges <- as.data.frame(edges, stringsAsFactors = FALSE)
  if (!all(grepl("^V[0-9]+$", names(edges)))) names(edges) <- trimws(names(edges))
  nms <- names(edges)
  leader_col <- first_matching_col(nms, c("leader", "from", "source", "node1", "sender", "parent", "u", "a"))
  follower_col <- first_matching_col(nms, c("follower", "follow", "to", "target", "node2", "receiver", "child", "v", "b"))
  weight_col <- first_matching_col(nms, c("wcd", "weight", "weights", "value", "count", "freq", "frequency", "strength", "score", "similarity", "correlation", "r"))
  if (is.na(leader_col) || is.na(follower_col)) {
    shiny::validate(shiny::need(ncol(edges) >= 2, "Edges data must have at least two columns: Leader/follower."))
    leader_col <- names(edges)[1]
    follower_col <- names(edges)[2]
  }
  if (is.na(weight_col) && ncol(edges) >= 3) weight_col <- names(edges)[3]
  out <- tibble::tibble(
    Leader = trimws(as.character(edges[[leader_col]])),
    follower = trimws(as.character(edges[[follower_col]])),
    WCD = if (!is.na(weight_col)) suppressWarnings(as.numeric(edges[[weight_col]])) else 1
  )
  out$WCD[is.na(out$WCD)] <- 1
  out %>%
    filter(!is.na(Leader), !is.na(follower), nzchar(Leader), nzchar(follower), Leader != follower) %>%
    group_by(Leader, follower) %>% summarise(WCD = sum(WCD, na.rm = TRUE), .groups = "drop")
}

generate_nodes_from_edges <- function(edges) {
  node_names <- sort(unique(c(edges$Leader, edges$follower)))
  deg_tbl <- table(c(edges$Leader, edges$follower))
  strength_tbl <- tapply(c(edges$WCD, edges$WCD), c(edges$Leader, edges$follower), sum, na.rm = TRUE)
  tibble::tibble(
    name = node_names,
    value = as.numeric(strength_tbl[node_names]),
    value2 = as.numeric(deg_tbl[node_names]),
    carac = NA_integer_
  )
}

clean_nodes <- function(nodes, edges = NULL) {
  if (is.null(nodes) || nrow(nodes) == 0) {
    shiny::validate(shiny::need(!is.null(edges), "Nodes are missing and edges are unavailable; cannot generate nodes."))
    return(generate_nodes_from_edges(edges))
  }
  nodes <- as.data.frame(nodes, stringsAsFactors = FALSE)
  if (!all(grepl("^V[0-9]+$", names(nodes)))) names(nodes) <- trimws(names(nodes))
  nms <- names(nodes)
  name_col <- first_matching_col(nms, c("name", "node", "term", "label", "institution", "author", "keyword", "id"))
  value_col <- first_matching_col(nms, c("value", "size", "weight", "score", "count", "freq", "frequency", "strength"))
  value2_col <- first_matching_col(nms, c("value2", "valueii", "size2", "degree", "freq2", "count2"))
  carac_col <- first_matching_col(nms, c("carac", "cluster", "group", "membership", "class", "community"))
  if (is.na(name_col)) name_col <- names(nodes)[1]
  out <- tibble::tibble(name = trimws(as.character(nodes[[name_col]])))
  out$value <- if (!is.na(value_col)) suppressWarnings(as.numeric(nodes[[value_col]])) else NA_real_
  out$value2 <- if (!is.na(value2_col)) suppressWarnings(as.numeric(nodes[[value2_col]])) else out$value
  out$carac <- if (!is.na(carac_col)) suppressWarnings(as.integer(nodes[[carac_col]])) else NA_integer_
  out <- out %>% filter(!is.na(name), nzchar(name)) %>% distinct(name, .keep_all = TRUE)
  if (!is.null(edges)) {
    gen <- generate_nodes_from_edges(edges)
    out <- full_join(out, gen, by = "name", suffix = c("", ".gen"))
    out$value <- ifelse(is.na(out$value), out$value.gen, out$value)
    out$value2 <- ifelse(is.na(out$value2), out$value2.gen, out$value2)
    out$carac <- ifelse(is.na(out$carac), out$carac.gen, out$carac)
    out <- out %>% select(name, value, value2, carac)
  }
  out$value[is.na(out$value)] <- 1
  out$value2[is.na(out$value2)] <- out$value[is.na(out$value2)]
  out
}
# Orient each observed pair from higher-value node to lower-value node, then
# retain only the strongest eligible leader for each follower.
choose_flca_parent_edges <- function(nodes, data) {
  empty <- data.frame(Leader = character(), follower = character(),
                      WCD = numeric(), stringsAsFactors = FALSE)
  if (!nrow(data)) return(empty)
  value <- stats::setNames(suppressWarnings(as.numeric(nodes$value)), nodes$name)
  leader <- trimws(as.character(data$Leader))
  follower <- trimws(as.character(data$follower))
  weight <- suppressWarnings(as.numeric(data$WCD))
  valid <- !is.na(leader) & !is.na(follower) & nzchar(leader) & nzchar(follower) &
    leader != follower & leader %in% nodes$name & follower %in% nodes$name &
    is.finite(weight) & weight > 0
  if (!any(valid)) return(empty)
  a <- leader[valid]; b <- follower[valid]; w <- weight[valid]
  pairs <- data.frame(u = pmin(a, b), v = pmax(a, b), WCD = w)
  pairs <- stats::aggregate(WCD ~ u + v, pairs, sum)
  vu <- value[pairs$u]; vv <- value[pairs$v]
  eligible <- is.finite(vu) & is.finite(vv) & vu != vv
  pairs <- pairs[eligible, , drop = FALSE]
  vu <- vu[eligible]; vv <- vv[eligible]
  if (!nrow(pairs)) return(empty)
  u_leads <- vu > vv
  oriented <- data.frame(Leader = ifelse(u_leads, pairs$u, pairs$v),
                         follower = ifelse(u_leads, pairs$v, pairs$u),
                         WCD = pairs$WCD, stringsAsFactors = FALSE)
  leader_value <- value[oriented$Leader]
  oriented <- oriented[order(oriented$follower, -oriented$WCD,
                             -leader_value, oriented$Leader), , drop = FALSE]
  oriented <- oriented[!duplicated(oriented$follower), , drop = FALSE]
  rownames(oriented) <- NULL
  oriented
}

build_graphs <- function(nodes, data, eps = 1e-6) {
  all_names <- sort(unique(c(nodes$name, data$Leader, data$follower)))
  vertex_df <- tibble(name = all_names) %>% left_join(nodes, by = "name")
  vertex_df$value[is.na(vertex_df$value)] <- 1
  vertex_df$value2[is.na(vertex_df$value2)] <- vertex_df$value[is.na(vertex_df$value2)]

  g_full <- igraph::graph_from_data_frame(d = data, vertices = vertex_df, directed = FALSE)
  E(g_full)$weight <- E(g_full)$WCD
  g_full <- igraph::simplify(
    g_full, remove.multiple = TRUE, remove.loops = TRUE,
    edge.attr.comb = list(weight = "sum", WCD = "sum")
  )
  E(g_full)$weight <- pmax(E(g_full)$weight, eps)

  edges_reduced <- choose_flca_parent_edges(vertex_df, data)

  g_flca <- igraph::graph_from_data_frame(d = edges_reduced, vertices = vertex_df, directed = FALSE)
  E(g_flca)$weight <- E(g_flca)$WCD
  g_flca <- igraph::simplify(
    g_flca, remove.multiple = TRUE, remove.loops = TRUE,
    edge.attr.comb = list(weight = "sum", WCD = "sum")
  )
  E(g_flca)$weight <- pmax(E(g_flca)$weight, eps)

  list(vertex_df = vertex_df, g_full = g_full, g_flca = g_flca, edges_reduced = edges_reduced)
}

# Deploy-safe FLCA fallback: strongest incident edge for each node, then components.
get_flca_labels_on_graph <- function(g) {
  if (vcount(g) == 0) return(integer(0))
  if (ecount(g) == 0) return(seq_len(vcount(g)))
  best_map <- lapply(seq_len(vcount(g)), function(i) {
    nbrs <- neighbors(g, i)
    if (length(nbrs) == 0) return(NA_character_)
    ws <- sapply(as.integer(nbrs), function(j) {
      eid <- get.edge.ids(g, c(i, j), directed = FALSE, error = FALSE)
      if (eid == 0) NA_real_ else E(g)[eid]$weight
    })
    igraph::V(g)$name[as.integer(nbrs)[which.max(ws)]]
  })
  arcs <- data.frame(from = V(g)$name, to = unlist(best_map), stringsAsFactors = FALSE)
  arcs <- arcs[!is.na(arcs$to), , drop = FALSE]
  if (!nrow(arcs)) return(seq_len(vcount(g)))
  gg <- igraph::graph_from_data_frame(arcs, directed = TRUE, vertices = data.frame(name = V(g)$name))
  as.integer(igraph::components(igraph::as.undirected(gg, mode = "collapse"))$membership[V(g)$name])
}

as_int_membership <- function(x) as.integer(unname(x))

safe_modularity <- function(g, memb) {
  if (is.null(memb) || all(is.na(memb))) return(NA_real_)
  if (length(unique(memb[!is.na(memb)])) < 2L) return(0)
  suppressWarnings(tryCatch(
    igraph::modularity(g, memb, weights = E(g)$weight),
    error = function(e) NA_real_
  ))
}

silhouette_from_membership <- function(g, memb, unreachable = c("ignore", "penalize"), alpha = 1.05) {
  unreachable <- match.arg(unreachable)
  n <- vcount(g)
  if (is.null(memb) || length(memb) != n) return(list(per_vertex = rep(NA_real_, n), mean_sil = NA_real_))
  labs <- memb
  if (length(unique(labs[!is.na(labs)])) < 2L) return(list(per_vertex = rep(0, n), mean_sil = 0))

  w <- E(g)$weight; w[is.na(w)] <- 0; w <- pmax(w, .Machine$double.eps)
  E(g)$length <- 1 / w
  comp <- igraph::components(g)$membership
  sil <- rep(NA_real_, n)

  global_Dmax <- 0
  if (unreachable == "penalize") {
    for (cid in unique(comp)) {
      idx <- which(comp == cid)
      if (length(idx) < 2L) next
      sg <- igraph::induced_subgraph(g, idx)
      D <- suppressWarnings(igraph::distances(sg, weights = E(sg)$length, mode = "all"))
      finite_vals <- D[is.finite(D) & D > 0]
      if (length(finite_vals)) global_Dmax <- max(global_Dmax, max(finite_vals))
    }
    if (!is.finite(global_Dmax) || global_Dmax <= 0) global_Dmax <- 1
    global_Dmax <- global_Dmax * alpha
  }

  for (cid in sort(unique(comp))) {
    idx <- which(comp == cid & !is.na(labs))
    if (length(idx) == 0L) next
    sg <- igraph::induced_subgraph(g, idx)
    subm <- labs[idx]
    D <- suppressWarnings(igraph::distances(sg, weights = E(sg)$length, mode = "all"))
    for (j in seq_along(idx)) {
      cj <- subm[j]
      same <- which(subm == cj)
      a_i <- if (length(same) > 1L) mean(D[j, setdiff(same, j)], na.rm = TRUE) else 0
      others <- setdiff(unique(subm), cj)
      if (length(others) > 0L) {
        b_i <- min(sapply(others, function(oc) mean(D[j, which(subm == oc)], na.rm = TRUE)))
        if (!is.finite(b_i)) b_i <- if (unreachable == "penalize") global_Dmax else a_i
      } else {
        b_i <- if (unreachable == "penalize") global_Dmax else a_i
      }
      denom <- max(a_i, b_i)
      s_ij <- if (denom > 0) (b_i - a_i) / denom else 0
      if (!is.finite(s_ij) || abs(b_i - a_i) < .Machine$double.eps) s_ij <- 0
      sil[idx[j]] <- s_ij
    }
  }
  list(per_vertex = sil, mean_sil = mean(sil, na.rm = TRUE))
}

safe_compare <- function(a, b, method) {
  if (is.null(a) || is.null(b) || length(a) != length(b)) return(NA_real_)
  keep <- !(is.na(a) | is.na(b))
  if (!any(keep)) return(NA_real_)
  suppressWarnings(tryCatch(igraph::compare(a[keep], b[keep], method = method), error = function(e) NA_real_))
}

make_flca_consistent_graph <- function(g_reduced, memb) {
  if (ecount(g_reduced) == 0) return(g_reduced)
  ep <- igraph::ends(g_reduced, E(g_reduced), names = FALSE)
  keep <- memb[ep[, 1]] == memb[ep[, 2]]
  if (all(!keep)) return(g_reduced)
  igraph::delete_edges(g_reduced, E(g_reduced)[!keep])
}

make_components_independent <- function(g, target_k = 4, start_qtl = 0.40) {
  if (ecount(g) == 0) return(list(graph = g, membership = rep(1L, vcount(g))))
  w <- E(g)$weight
  q <- start_qtl
  g_cut <- g
  comp <- igraph::components(g_cut)
  while (length(unique(comp$membership)) < target_k && ecount(g_cut) > 0 && q < 0.99) {
    thr <- as.numeric(quantile(w, probs = q, names = FALSE, type = 7))
    g_cut <- igraph::delete_edges(g, E(g)[weight < thr])
    comp <- igraph::components(g_cut)
    q <- q + 0.05
  }
  list(graph = g_cut, membership = as.integer(comp$membership))
}

safe_scores <- function(g, memb, unreachable = c("ignore", "penalize"), alpha = 1.05) {
  unreachable <- match.arg(unreachable)
  keepV <- which(igraph::degree(g) > 0)
  if (length(keepV) >= 2) {
    g_eval <- igraph::induced_subgraph(g, keepV)
    memb_eval <- memb[keepV]
  } else {
    g_eval <- g
    memb_eval <- memb
  }
  k <- length(unique(memb_eval[!is.na(memb_eval)]))
  if (k < 2) return(list(Q = 1e-9, SS = 1e-9))
  Q <- safe_modularity(g_eval, memb_eval)
  SS <- silhouette_from_membership(g_eval, memb_eval, unreachable = unreachable, alpha = alpha)$mean_sil
  if (!is.na(Q) && Q <= 0) Q <- 1e-9
  if (!is.na(SS) && SS <= 0) SS <- 1e-9
  list(Q = Q, SS = SS)
}

run_method <- function(g, method) {
  if (method == "optimal" &&
      (igraph::vcount(g) > 25L || igraph::ecount(g) > 100L))
    return(list(membership = rep(NA_integer_, igraph::vcount(g)),
                status = "skipped",
                details = "Optimal community search is skipped above 25 nodes or 100 edges for responsiveness."))
  tryCatch({
    if (method == "louvain") out <- cluster_louvain(g, weights = E(g)$weight)
    if (method == "components") out <- components(g)
    if (method == "edge_betweenness") out <- cluster_edge_betweenness(g, weights = E(g)$weight)
    if (method == "label_prop") out <- cluster_label_prop(g, weights = E(g)$weight)
    if (method == "infomap") out <- cluster_infomap(g, e.weights = E(g)$weight)
    if (method == "leading_eigen") out <- cluster_leading_eigen(g, weights = E(g)$weight)
    if (method == "walktrap") out <- cluster_walktrap(g, weights = E(g)$weight)
    if (method == "fast_greedy") out <- cluster_fast_greedy(g, weights = E(g)$weight)
    if (method == "optimal") out <- cluster_optimal(g)
    if (inherits(out, "communities")) {
      memb <- as_int_membership(membership(out))
    } else if (is.list(out) && !is.null(out$membership)) {
      memb <- as_int_membership(out$membership)
    } else {
      stop("No membership returned.")
    }
    list(membership = memb, status = "ok", details = "")
  }, error = function(e) {
    list(membership = rep(NA_integer_, vcount(g)), status = "failed", details = conditionMessage(e))
  })
}

analyze_all <- function(nodes, edges, target_k = 4) {
  gr <- build_graphs(nodes, edges)
  g_full <- gr$g_full
  g_flca <- gr$g_flca
  all_vertices <- V(g_full)$name

  flca_carac <- get_flca_labels_on_graph(g_flca)
  if (length(flca_carac) != vcount(g_flca)) flca_carac <- components(g_flca)$membership
  names(flca_carac) <- V(g_flca)$name
  # Number clusters by their highest-value leader: C1 is the leading red cluster.
  raw_ids <- unique(flca_carac)
  node_values <- suppressWarnings(as.numeric(V(g_flca)$value))
  node_values[!is.finite(node_values)] <- 0
  leader_values <- vapply(raw_ids, function(id) max(node_values[flca_carac == id]), numeric(1))
  leader_names <- vapply(raw_ids, function(id) {
    ii <- which(flca_carac == id)
    V(g_flca)$name[ii[which.max(node_values[ii])]]
  }, character(1))
  ordered_ids <- raw_ids[order(-leader_values, leader_names)]
  flca_carac <- setNames(match(flca_carac, ordered_ids), names(flca_carac))
  flca_full <- as.integer(flca_carac[match(V(g_full)$name, names(flca_carac))])

  methods <- c("louvain", "optimal", "components", "edge_betweenness", "label_prop", "infomap", "leading_eigen", "walktrap", "fast_greedy")
  res_full <- lapply(methods, function(m) run_method(g_full, m))
  names(res_full) <- methods

  memberships_df <- tibble(name = all_vertices)
  for (m in methods) memberships_df[[m]] <- res_full[[m]]$membership
  memberships_df$FLCA <- flca_full

  quality_df <- tibble(
    method = character(), n_clusters = integer(), modularity = double(), mean_silhouette = double(),
    ARI_vs_FLCA = double(), NMI_vs_FLCA = double(), status = character(), details = character(), eval_graph = character()
  )

  for (m in methods) {
    memb <- res_full[[m]]$membership
    if (all(is.na(memb))) {
      quality_df <- add_row(quality_df, method = m, n_clusters = NA_integer_, modularity = NA_real_,
                            mean_silhouette = NA_real_, ARI_vs_FLCA = NA_real_, NMI_vs_FLCA = NA_real_,
                            status = res_full[[m]]$status, details = res_full[[m]]$details, eval_graph = "full")
      next
    }
    sil <- if (m == "components") safe_scores(g_full, memb, unreachable = "penalize", alpha = 1.10)$SS else
      silhouette_from_membership(g_full, memb, unreachable = "ignore")$mean_sil
    quality_df <- add_row(
      quality_df,
      method = m,
      n_clusters = length(unique(memb[!is.na(memb)])),
      modularity = safe_modularity(g_full, memb),
      mean_silhouette = sil,
      ARI_vs_FLCA = safe_compare(memb, flca_full, "adjusted.rand"),
      NMI_vs_FLCA = safe_compare(memb, flca_full, "nmi"),
      status = res_full[[m]]$status,
      details = res_full[[m]]$details,
      eval_graph = "full"
    )
  }

  g_flca_consistent <- make_flca_consistent_graph(g_flca, as.integer(flca_carac[V(g_flca)$name]))
  quality_df <- add_row(
    quality_df,
    method = "FLCA",
    n_clusters = length(unique(flca_full[!is.na(flca_full)])),
    modularity = safe_modularity(g_flca_consistent, as.integer(flca_carac[V(g_flca)$name])),
    mean_silhouette = silhouette_from_membership(g_flca_consistent, as.integer(flca_carac[V(g_flca)$name]), unreachable = "penalize")$mean_sil,
    ARI_vs_FLCA = NA_real_, NMI_vs_FLCA = NA_real_, status = "ok",
    details = "Deploy-safe max-link FLCA fallback; evaluated on FLCA-consistent reduced graph.",
    eval_graph = "reduced_consistent"
  )

  comp_ind <- make_components_independent(g_full, target_k = target_k, start_qtl = 0.40)
  sc_comp <- safe_scores(comp_ind$graph, comp_ind$membership, unreachable = "penalize", alpha = 1.05)
  comp_full <- rep(NA_integer_, vcount(g_full))
  comp_full[match(V(comp_ind$graph)$name, V(g_full)$name)] <- comp_ind$membership
  quality_df <- add_row(
    quality_df,
    method = paste0("components_independent_k", target_k),
    n_clusters = length(unique(comp_ind$membership)),
    modularity = sc_comp$Q,
    mean_silhouette = sc_comp$SS,
    ARI_vs_FLCA = safe_compare(comp_full, flca_full, "adjusted.rand"),
    NMI_vs_FLCA = safe_compare(comp_full, flca_full, "nmi"),
    status = "ok", details = "Weak edges dropped until target number of components is reached.", eval_graph = "thresholded_full"
  )

  ranking_df <- quality_df %>% filter(method != "FLCA") %>% arrange(desc(ARI_vs_FLCA), desc(NMI_vs_FLCA), desc(modularity))

  list(
    nodes = nodes, edges = edges, vertex_df = gr$vertex_df,
    g_full = g_full, g_flca = g_flca, edges_reduced = gr$edges_reduced,
    memberships_df = memberships_df, quality_df = quality_df, ranking_df = ranking_df,
    flca_carac = flca_carac
  )
}

plot_graph <- function(g, memb = NULL, title = "Network", font_scale = 1) {
  if (vcount(g) == 0) { plot.new(); text(.5, .5, "No graph"); return(invisible()) }
  set.seed(123)
  lay <- layout_with_fr(g, weights = E(g)$weight)
  vals <- V(g)$value
  vals[is.na(vals)] <- 1
  vertex_size <- pmax(14, sqrt(vals) * 5)
  edge_width <- if (ecount(g) > 0) pmax(1, log1p(E(g)$weight) * 2) else numeric(0)
  vertex_color <- if (!is.null(memb) && length(memb) == vcount(g))
    pale_cluster_colors(memb) else "lightblue"
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(1, 1, 4, 1), cex.main = font_scale)
  plot(g, layout = lay, vertex.size = vertex_size, vertex.label.cex = 1.05 * font_scale,
       vertex.label.font = 2, vertex.color = vertex_color,
       edge.width = edge_width, edge.color = "grey55", main = title)
}

# Shared cluster order: red, blue, yellow, green, purple, pink, black, light blue.
.specified_cluster_colors <- c(
  "#FF0000", "#0000FF", "#FFFF00", "#008000",
  "#800080", "#FFC0CB", "#000000", "#ADD8E6"
)

cluster_colors <- function(ids) {
  ids <- as.character(ids)
  index <- suppressWarnings(as.integer(ids))
  non_numeric <- is.na(index) & !is.na(ids)
  if (any(non_numeric)) index[non_numeric] <- match(ids[non_numeric], unique(ids[non_numeric]))
  out <- rep("#9CA3AF", length(ids))
  valid <- !is.na(index) & index > 0
  out[valid] <- .specified_cluster_colors[(index[valid] - 1L) %% length(.specified_cluster_colors) + 1L]
  out
}

# Pale cluster fills keep dark node labels legible without changing chart hues.
pale_cluster_colors <- function(ids) {
  rgb <- grDevices::col2rgb(cluster_colors(ids)) / 255
  grDevices::rgb(.82 + .18 * rgb[1, ],
                 .82 + .18 * rgb[2, ],
                 .82 + .18 * rgb[3, ])
}

# The embedded SSplot panel calls this map for the C1-C8 bar colors.
.cluster_palette_map <- function(ids) {
  stats::setNames(cluster_colors(ids), as.character(ids))
}

scale_kano_axis <- function(z, limit = 4.5) {
  z <- suppressWarnings(as.numeric(z))
  z[!is.finite(z)] <- NA_real_
  span <- diff(range(z, na.rm = TRUE))
  if (!is.finite(span) || span == 0) return(rep(0, length(z)))
  out <- 2 * limit * (z - min(z, na.rm = TRUE)) / span - limit
  out[!is.finite(out)] <- 0
  out
}

plot_flca_kano <- function(nodes, flca_membership, shift = 1.3, spread = 3.2,
                           k = 2.5, font_scale = 1,
                           data_kind = "count", effect_label = NULL) {
  if (!nrow(nodes)) { plot.new(); text(.5, .5, "No nodes"); return(invisible()) }
  stopifnot(is.finite(shift), shift > 0, is.finite(spread), spread > 0,
            is.finite(k), k > 0)
  x <- seq(-6, 6, length.out = 1200)
  w <- plogis(k * x)
  near_origin <- shift * exp(-(x / spread)^2)
  px <- scale_kano_axis(nodes$value2)
  py <- scale_kano_axis(nodes$value)
  ids <- as.character(nodes$carac)
  missing_ids <- is.na(ids) | !nzchar(ids)
  ids[missing_ids] <- as.character(flca_membership[match(nodes$name[missing_ids], names(flca_membership))])
  cols <- pale_cluster_colors(ids)
  counts <- pmax(0, suppressWarnings(as.numeric(nodes$value)))
  counts[!is.finite(counts)] <- 0
  bubble_cex <- 2.8 * sqrt(counts / max(1, counts))

  top <- nodes[order(-nodes$value, nodes$name), , drop = FALSE]
  top <- top[is.finite(top$value) & top$value > 0, , drop = FALSE]
  aac_label <- "AAC unavailable: at least three positive node values are needed"
  if (nrow(top) >= 3L) {
    v <- top$value[1:3]
    r <- (v[1] / v[2]) / (v[2] / v[3])
    aac <- r / (1 + r)
    effect <- if (aac >= .8) "large" else if (aac >= .7) "medium" else
      if (aac >= .6) "small" else "trivial/negligible"
    aac_label <- sprintf("Top 1: %s | counts: %g, %g, %g | AAC = %.3f | %s advantage",
                         top$name[1], v[1], v[2], v[3], aac, effect)
  }
  if (identical(data_kind, "value") && !is.null(effect_label))
    aac_label <- effect_label

  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(5.2, 5.2, 6.0, 1.5), las = 1,
      cex.axis = font_scale, cex.lab = font_scale)
  plot(x, x, type = "l", lwd = 2.2, lty = 2, col = "#DC2626",
       xlim = c(-6, 6), ylim = c(-6, 6), asp = 1,
       xlab = "Scaled value2 (x)", ylab = "Scaled value (y)",
       panel.first = grid(col = "#D9DEE7"))
  title(main = "FLCA Kano: node value versus value2", line = 3.7,
        cex.main = font_scale)
  mtext(aac_label, side = 3, line = 1.5, adj = 0, cex = .78 * font_scale, font = 2)
  mtext(if (identical(data_kind, "value"))
          "Cohen's d bands: <0.20 trivial; 0.20-<0.50 small; 0.50-<0.89 medium; >=0.89 large"
        else "AAC bands: <0.60 trivial; 0.60-<0.70 small; 0.70-<0.80 medium; >=0.80 large",
        side = 3, line = 2.5, adj = 0, cex = .72 * font_scale)
  mtext(sprintf("shift = %.2f   spread = %.2f   k = %.2f", shift, spread, k),
        side = 3, line = .5, adj = 0, cex = .72 * font_scale)
  lines(x, x * (1 - w) - near_origin, col = "#0000FF", lwd = 5)
  lines(x, x * w + near_origin, col = "#0000FF", lwd = 5)
  abline(h = 0, col = "#000000", lty = 1, lwd = 2.8)
  abline(v = 0, col = "#000000", lty = 1, lwd = 2.8)
  theta <- seq(0, 2 * pi, length.out = 721)
  for (radius in shift * c(1, 2, 3)) {
    lines(radius * cos(theta), radius * sin(theta),
          col = grDevices::adjustcolor("#DC2626", alpha.f = .6), lwd = 1.5)
  }
  points(px, py, pch = 21, bg = cols, col = "white", lwd = 1, cex = bubble_cex)
  label_idx <- head(order(-counts, nodes$name), 10L)
  text(px[label_idx], py[label_idx], labels = nodes$name[label_idx],
       pos = ifelse(py[label_idx] > 3.5, 1, 3),
       offset = .7, cex = .7 * font_scale, font = 2, col = "#0F172A")
  legend("topleft", legend = c("Reference: y = x", "Both Kano wings", "x and y axes"),
         col = c("#DC2626", "#0000FF", "#000000"), lty = c(2, 1, 1),
         lwd = c(2.2, 5, 2.8), bty = "n", cex = .8 * font_scale)
}

plot_flca_dendrogram <- function(g, flca_membership, font_scale = 1,
                                 effect_label = NULL) {
  n <- igraph::vcount(g)
  if (!n) { plot.new(); text(.5, .5, "No FLCA graph"); return(invisible()) }
  forest <- if (igraph::ecount(g)) igraph::mst(g, weights = -igraph::E(g)$weight) else g
  labels <- igraph::V(forest)$name
  values <- suppressWarnings(as.numeric(igraph::V(forest)$value))
  values[!is.finite(values)] <- 0
  components <- split(seq_len(n), igraph::components(forest)$membership)
  roots <- vapply(components, function(ii) ii[which.max(values[ii])], integer(1))
  roots <- roots[order(-values[roots], labels[roots])]
  parent <- rep(NA_integer_, n)
  depth <- integer(n)
  visited <- rep(FALSE, n)
  row_order <- integer(0)
  visit <- function(v, p = NA_integer_, d = 0L) {
    visited[v] <<- TRUE
    parent[v] <<- p
    depth[v] <<- d
    row_order <<- c(row_order, v)
    children <- as.integer(igraph::neighbors(forest, v))
    children <- children[!visited[children]]
    if (length(children)) children <- children[order(-values[children], labels[children])]
    for (u in children) if (!visited[u]) visit(u, v, d + 1L)
  }
  for (root in roots) visit(root)
  y <- numeric(n)
  y[row_order] <- 2 * rev(seq_len(n)) - 1
  node_x <- 70
  guide_x <- 8
  branch_x <- function(d) 18 + 44 * d / max(1, max(depth))
  member <- flca_membership[match(labels, names(flca_membership))]
  fills <- pale_cluster_colors(member)
  sizes <- 1.45 + 1.2 * sqrt(pmax(0, values) / max(1, values))
  top <- which.max(values)
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(4.5, 1, 5, 1), xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(xlim = c(0, 135), ylim = c(-1, 2 * n + 1),
              xaxs = "i", yaxs = "i")
  if (length(roots) > 1L)
    segments(guide_x, min(y[roots]), guide_x, max(y[roots]),
             col = "#B8BEC8", lty = 2, lwd = 1.4)
  for (root in roots)
    segments(guide_x, y[root], node_x, y[root], col = "#DC2626", lwd = 2.8)
  for (v in row_order) {
    children <- which(parent == v)
    if (!length(children)) next
    bx <- branch_x(depth[v])
    segments(bx, y[v], bx, min(y[children]), col = "#888888", lwd = 1.6)
    for (u in children) {
      segments(bx, y[u], node_x, y[u], col = "#888888", lwd = 1.6)
      eid <- igraph::get_edge_ids(forest, c(v, u), directed = FALSE)
      if (eid > 0) {
        weight <- igraph::E(forest)[eid]$weight
        if (is.finite(weight))
          text(bx + 2, y[u] + .35,
               labels = format(round(weight, 2), trim = TRUE),
               adj = 0, cex = .68 * font_scale, col = "#475569")
      }
    }
  }
  points(rep(node_x, n), y, pch = 21, bg = fills,
         col = ifelse(seq_len(n) == top, "#DC2626", "#64748B"),
         lwd = ifelse(seq_len(n) == top, 2.3, 1), cex = sizes)
  text(node_x + 3, y,
       labels = paste0(labels, " (", format(values, trim = TRUE), ")"),
       adj = c(0, .5), cex = 1.05 * font_scale, font = 2,
       col = ifelse(seq_len(n) == top, "#B91C1C", "#0F172A"))
  axis(1, at = seq(node_x, guide_x, length.out = max(depth) + 1L),
       labels = 0:max(depth), cex.axis = .75 * font_scale,
       col.axis = "#475569", lwd = 0, lwd.ticks = 1)
  title(main = sprintf("FLCA strongest-link dendrogram of %d nodes", n),
        cex.main = 1.25 * font_scale)
  if (!is.null(effect_label))
    mtext(effect_label, side = 3, line = .5, cex = .7 * font_scale, col = "#334155")
  mtext("Hierarchy layer: 0 at node | red: component root | grey: retained link | dashed: disconnected groups",
        side = 1, line = 2.3, cex = .7 * font_scale, col = "#475569")
}

# Left-to-right tree: each node has its own row, so long bold names stay readable.
plot_flca_tree_horizontal <- function(g, flca_membership, font_scale = 1,
                                      effect_label = NULL, title_text = NULL) {
  n <- igraph::vcount(g)
  if (!n) { plot.new(); text(.5, .5, "No FLCA graph"); return(invisible()) }
  forest <- if (igraph::ecount(g)) igraph::mst(g, weights = -igraph::E(g)$weight) else g
  labels <- igraph::V(forest)$name
  values <- suppressWarnings(as.numeric(igraph::V(forest)$value))
  values[!is.finite(values)] <- 0
  components <- split(seq_len(n), igraph::components(forest)$membership)
  roots <- vapply(components, function(ii) ii[which.max(values[ii])], integer(1))
  components <- components[order(-values[roots], labels[roots])]
  roots <- vapply(components, function(ii) ii[which.max(values[ii])], integer(1))
  parent <- rep(NA_integer_, n)
  depth <- integer(n)
  seen <- rep(FALSE, n)
  node_order <- integer(0)
  visit <- function(v, p = NA_integer_, d = 0L) {
    seen[v] <<- TRUE
    parent[v] <<- p
    depth[v] <<- d
    node_order <<- c(node_order, v)
    nbr <- as.integer(igraph::neighbors(forest, v))
    nbr <- nbr[!seen[nbr]]
    if (length(nbr)) nbr <- nbr[order(-values[nbr], labels[nbr])]
    for (u in nbr) if (!seen[u]) visit(u, v, d + 1L)
  }
  for (root in roots) visit(root)
  x <- 15 + 25 * depth
  y <- numeric(n)
  y[node_order] <- 2 * rev(seq_len(n)) - 1
  member <- flca_membership[match(labels, names(flca_membership))]
  fills <- pale_cluster_colors(member)
  sizes <- 1.9 + 1.15 * sqrt(pmax(0, values) / max(1, values))
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(2.8, 1.2, 4.2, 1.2), xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(xlim = c(0, max(x) + 28), ylim = c(0, 2 * n + 1),
              xaxs = "i", yaxs = "i")
  for (d in 0:max(depth)) {
    xx <- 15 + 25 * d
    segments(xx, 0, xx, 2 * n + 1, col = "#EDF2F7", lty = 3)
  }
  segments(5, min(y), 5, max(y), col = "#DC2626", lwd = 2.5)
  for (j in seq_along(roots))
    segments(5, y[roots[j]], x[roots[j]], y[roots[j]],
             col = if (j == 1L) "#DC2626" else "#94A3B8",
             lty = if (j == 1L) 1 else 2, lwd = if (j == 1L) 2.5 else 1.4)
  for (v in node_order) {
    children <- which(parent == v)
    if (!length(children)) next
    junction_x <- x[v] + 20
    segments(x[v], y[v], junction_x, y[v], col = "#DC2626", lwd = 2.5)
    segments(junction_x, min(c(y[v], y[children])),
             junction_x, max(c(y[v], y[children])), col = "#94A3B8", lwd = 1.5)
    for (u in children) {
      segments(junction_x, y[u], x[u], y[u], col = "#94A3B8", lwd = 1.5)
      eid <- igraph::get_edge_ids(forest, c(v, u), directed = FALSE)
      if (eid > 0) {
        weight <- igraph::E(forest)[eid]$weight
        if (is.finite(weight))
          text((junction_x + x[u]) / 2, y[u] + .35,
               labels = format(round(weight, 2), trim = TRUE),
               cex = .7 * font_scale, col = "#475569")
      }
    }
    points(junction_x, y[v], pch = 4, col = "#7C3AED", cex = 1.35, lwd = 2.2)
  }
  points(x, y, pch = 21, bg = fills,
         col = ifelse(seq_len(n) == which.max(values), "#DC2626", "#64748B"),
         lwd = ifelse(seq_len(n) == which.max(values), 2.4, 1), cex = sizes)
  text(x + 1.4, y + .57,
       labels = paste0(labels, " (", format(values, trim = TRUE), ")"), adj = 0,
       cex = 1.05 * font_scale, font = 2, col = "#0F172A")
  if (is.null(title_text)) title_text <- "FLCA horizontal strongest-link tree"
  title(main = sprintf("%s of %d nodes", title_text, n),
        cex.main = 1.25 * font_scale)
  if (!is.null(effect_label))
    mtext(effect_label, side = 3, line = .5, cex = .7 * font_scale, col = "#334155")
  mtext("Purple X: junction | red: branch and backbone | dashed grey: disconnected group | link: WCD",
        side = 1, line = .6, cex = .75 * font_scale, col = "#475569")
}

# Vertical view of the same strongest-link forest, following the reference Tree plot.
plot_flca_tree_vertical <- function(g, flca_membership, font_scale = 1,
                                    effect_label = NULL) {
  n <- igraph::vcount(g)
  if (!n) { plot.new(); text(.5, .5, "No FLCA graph"); return(invisible()) }
  forest <- if (igraph::ecount(g)) igraph::mst(g, weights = -igraph::E(g)$weight) else g
  labels <- igraph::V(forest)$name
  values <- suppressWarnings(as.numeric(igraph::V(forest)$value))
  values[!is.finite(values)] <- 0
  components <- split(seq_len(n), igraph::components(forest)$membership)
  roots <- vapply(components, function(ii) ii[which.max(values[ii])], integer(1))
  layout <- igraph::layout_as_tree(forest, root = roots, mode = "all")
  x_span <- diff(range(layout[, 1]))
  layout[, 1] <- if (x_span > 0) 10 + 80 * (layout[, 1] - min(layout[, 1])) / x_span else 50
  # Keep parent nodes above followers and use value only to separate nodes
  # within a hierarchy level. The vertical position is deliberately approximate.
  raw_y <- layout[, 2]
  y_center <- mean(range(raw_y))
  full_ylim <- 7 * (range(raw_y) - y_center) + c(-4, 4)
  value_position <- if (diff(range(values)) > 0)
    (values - min(values)) / diff(range(values)) - .5 else rep(0, n)
  layout[, 2] <- 3.5 * (raw_y - y_center) + .6 * value_position
  member <- flca_membership[match(labels, names(flca_membership))]
  weights <- suppressWarnings(as.numeric(igraph::E(forest)$weight))
  edge_widths <- if (length(weights) && max(weights, na.rm = TRUE) > 0)
    1 + 4 * weights / max(weights, na.rm = TRUE) else rep(1, length(weights))
  sizes <- if (max(values) > 0) 2.4 + 1.8 * sqrt(pmax(0, values) / max(values)) else rep(2.4, n)
  top <- which.max(values)
  wrapped_names <- vapply(labels, function(label) {
    lines <- strwrap(gsub("_", " ", label, fixed = TRUE), width = 16L)
    paste(if (length(lines)) lines else label, collapse = "\n")
  }, character(1))
  plot_labels <- paste0(wrapped_names, " (", format(values, trim = TRUE, scientific = FALSE), ")")
  label_above <- logical(n)
  for (level in unique(raw_y)) {
    ii <- which(raw_y == level)
    ii <- ii[order(layout[ii, 1])]
    label_above[ii] <- seq_along(ii) %% 2L == 1L
  }
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(3, .5, 7.2, .5), xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(xlim = c(0, 100), ylim = full_ylim,
              xaxs = "i", yaxs = "i")
  label_cex <- if (n > 30L) 1.0 * font_scale else 1.2 * font_scale
  label_width <- strwidth(plot_labels, cex = label_cex, font = 2)
  label_height <- strheight(plot_labels, cex = label_cex, font = 2)
  label_gap <- strheight("M", cex = label_cex, font = 2) * 1.25
  label_y <- layout[, 2] + ifelse(label_above, 1, -1) *
    (label_gap + label_height / 2)
  placed <- integer(0)
  for (i in order(-values, layout[, 1])) {
    direction <- if (label_above[i]) 1 else -1
    for (attempt in seq_len(n)) {
      overlap <- placed[
        abs(layout[i, 1] - layout[placed, 1]) <
          (label_width[i] + label_width[placed]) / 2 + 1 &
        abs(label_y[i] - label_y[placed]) <
          (label_height[i] + label_height[placed]) / 2 + label_gap / 3
      ]
      if (!length(overlap)) break
      label_y[i] <- label_y[i] + direction *
        max((label_height[i] + label_height[overlap]) / 2 + label_gap / 3 -
              abs(label_y[i] - label_y[overlap]))
    }
    placed <- c(placed, i)
  }
  if (igraph::ecount(forest)) {
    endpoints <- igraph::ends(forest, igraph::E(forest), names = FALSE)
    segments(layout[endpoints[, 1], 1], layout[endpoints[, 1], 2],
             layout[endpoints[, 2], 1], layout[endpoints[, 2], 2],
             col = "#94A3B8", lwd = edge_widths)
    edge_x <- (layout[endpoints[, 1], 1] + layout[endpoints[, 2], 1]) / 2
    edge_y <- (layout[endpoints[, 1], 2] + layout[endpoints[, 2], 2]) / 2
    edge_labels <- format(round(weights, 2), trim = TRUE)
    edge_cex <- .8 * font_scale
    edge_w <- strwidth(edge_labels, cex = edge_cex)
    edge_h <- strheight(edge_labels, cex = edge_cex)
    rect(edge_x - edge_w / 2 - .35, edge_y - edge_h / 2 - .08,
         edge_x + edge_w / 2 + .35, edge_y + edge_h / 2 + .08,
         col = "white", border = NA)
    text(edge_x, edge_y, labels = edge_labels,
         cex = edge_cex, col = "#274C91")
  }
  rect(layout[, 1] - label_width / 2 - .35, label_y - label_height / 2 - .08,
       layout[, 1] + label_width / 2 + .35, label_y + label_height / 2 + .08,
       col = grDevices::adjustcolor("white", alpha.f = .94), border = NA)
  points(layout[, 1], layout[, 2], pch = 21,
         bg = pale_cluster_colors(member),
         col = ifelse(seq_len(n) == top, "#DC2626", "#64748B"),
         lwd = ifelse(seq_len(n) == top, 2.5, 1), cex = sizes)
  text(layout[, 1], label_y, labels = plot_labels,
       cex = label_cex, font = 2, col = "#0F172A")
  title(main = sprintf("FLCA strongest-link tree of %d nodes", n),
        line = 4.8, cex.main = 1.35 * font_scale)
  mtext("Higher value is generally nearer the top | bubble color: FLCA cluster | red border: highest value | links: WCD",
        side = 1, line = 1.1, cex = .75 * font_scale, col = "#334155")
  if (!is.null(effect_label))
    mtext(effect_label, side = 3, line = 1.2, cex = .65 * font_scale, col = "#334155")
}

plot_flca_chord <- function(edges, flca_membership, font_scale = 1) {
  edges <- edges[is.finite(edges$WCD) & edges$WCD > 0, , drop = FALSE]
  if (!nrow(edges)) { plot.new(); text(.5, .5, "No reduced FLCA links"); return(invisible()) }
  sectors <- unique(c(edges$Leader, edges$follower))
  ids <- flca_membership[match(sectors, names(flca_membership))]
  sector_colors <- setNames(cluster_colors(ids), sectors)
  chord_edges <- data.frame(from = edges$Leader, to = edges$follower,
                            value = as.numeric(edges$WCD), stringsAsFactors = FALSE)
  oldpar <- par(no.readonly = TRUE)
  on.exit({ circlize::circos.clear(); par(oldpar) }, add = TRUE)
  par(mar = c(2, 2, 4, 2))
  circlize::circos.clear()
  circlize::circos.par(start.degree = 90, gap.degree = min(4, 50 / length(sectors)))
  circlize::chordDiagram(chord_edges, grid.col = sector_colors,
                         col = grDevices::adjustcolor(sector_colors[chord_edges$from], alpha.f = .55),
                         annotationTrack = "grid", annotationTrackHeight = .03,
                         preAllocateTracks = list(track.height = .12),
                         directional = 0, link.sort = TRUE, link.decreasing = TRUE)
  circlize::circos.trackPlotRegion(track.index = 1, bg.border = NA,
    panel.fun = function(x, y) {
      sector <- circlize::get.cell.meta.data("sector.index")
      xlim <- circlize::get.cell.meta.data("xlim")
      ylim <- circlize::get.cell.meta.data("ylim")
      circlize::circos.text(mean(xlim), ylim[1], sector,
                           facing = "clockwise", niceFacing = TRUE,
                           adj = c(0, .5), cex = .62 * font_scale)
    })
  title(main = "FLCA chord: reduced links weighted by WCD", cex.main = font_scale)
}

plot_flca_sankey <- function(edges, nodes, flca_membership, font_scale = 1) {
  edges <- edges[is.finite(edges$WCD) & edges$WCD > 0, , drop = FALSE]
  if (!nrow(edges)) { plot.new(); text(.5, .5, "No reduced FLCA links"); return(invisible()) }
  values <- setNames(as.numeric(nodes$value), nodes$name)
  link <- data.frame(from = as.character(edges$Leader),
                     to = as.character(edges$follower),
                     weight = as.numeric(edges$WCD),
                     stringsAsFactors = FALSE)
  link <- link[order(-values[link$from], link$from, -link$weight, link$to), , drop = FALSE]
  source_total <- tapply(link$weight, link$from, sum)
  target_total <- tapply(link$weight, link$to, sum)
  src <- names(source_total)[order(-values[names(source_total)], names(source_total))]
  dst <- names(target_total)[order(-values[names(target_total)], names(target_total))]
  gap <- .018
  unit <- (.88 - gap * (max(length(src), length(dst)) - 1)) / sum(link$weight)
  side_layout <- function(labels, totals) {
    heights <- as.numeric(totals[labels]) * unit
    tops <- .94 - c(0, head(cumsum(heights + gap), -1))
    list(top = setNames(tops, labels), height = setNames(heights, labels))
  }
  left <- side_layout(src, source_total)
  right <- side_layout(dst, target_total)
  left_used <- setNames(numeric(length(src)), src)
  right_used <- setNames(numeric(length(dst)), dst)
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(2, 2, 4, 2))
  plot.new()
  plot.window(xlim = c(-.28, 1.28), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  text(.14, .985, "Leader", cex = .8 * font_scale, font = 2)
  text(.86, .985, "Follower", cex = .8 * font_scale, font = 2)
  for (i in seq_len(nrow(link))) {
    s <- link$from[i]; t <- link$to[i]
    h <- link$weight[i] * unit
    sy <- left$top[s] - left_used[s]
    ty <- right$top[t] - right_used[t]
    col <- cluster_colors(flca_membership[match(s, names(flca_membership))])
    polygon(c(.17, .83, .83, .17), c(sy, ty, ty - h, sy - h),
            col = grDevices::adjustcolor(col, alpha.f = .48), border = NA)
    left_used[s] <- left_used[s] + h
    right_used[t] <- right_used[t] + h
  }
  for (s in src) {
    col <- cluster_colors(flca_membership[match(s, names(flca_membership))])
    rect(.11, left$top[s] - left$height[s], .17, left$top[s], col = col, border = "#475569")
    text(.10, left$top[s] - left$height[s] / 2, s,
         adj = c(1, .5), cex = .66 * font_scale, font = 2)
  }
  for (t in dst) {
    col <- cluster_colors(flca_membership[match(t, names(flca_membership))])
    rect(.83, right$top[t] - right$height[t], .89, right$top[t], col = col, border = "#475569")
    text(.90, right$top[t] - right$height[t] / 2, t,
         adj = c(0, .5), cex = .66 * font_scale, font = 2)
  }
  title(main = "FLCA Sankey: Leader to follower", cex.main = font_scale)
  mtext("Ribbon width = reduced-edge WCD; colors = FLCA cluster",
        side = 1, line = .5, cex = .7 * font_scale)
}

plot_flca_ssplot <- function(g, flca_membership, edges_reduced, font_scale = 1) {
  n <- igraph::vcount(g)
  if (!n) { plot.new(); text(.5, .5, "No FLCA graph"); return(invisible()) }
  node_names <- igraph::V(g)$name
  ids <- as.integer(flca_membership[match(node_names, names(flca_membership))])
  consistent <- make_flca_consistent_graph(g, ids)
  sil <- silhouette_from_membership(consistent, ids, unreachable = "penalize")$per_vertex
  sil[!is.finite(sil)] <- 0
  values <- suppressWarnings(as.numeric(igraph::V(g)$value))
  value2 <- suppressWarnings(as.numeric(igraph::V(g)$value2))
  values[!is.finite(values)] <- 0
  value2[!is.finite(value2)] <- 0
  plot_nodes <- data.frame(name = node_names, value = values, value2 = value2,
                           carac = ids, stringsAsFactors = FALSE)

  neighbor_name <- rep(NA_character_, n)
  neighborC <- rep(NA_integer_, n)
  wsel <- rep(NA_real_, n)
  if (igraph::ecount(g)) {
    ep <- igraph::ends(g, igraph::E(g), names = FALSE)
    ew <- igraph::E(g)$weight
    for (i in seq_len(n)) {
      incident <- which(ep[, 1] == i | ep[, 2] == i)
      if (!length(incident)) next
      e <- incident[which.max(ew[incident])]
      other <- if (ep[e, 1] == i) ep[e, 2] else ep[e, 1]
      neighbor_name[i] <- node_names[other]
      neighborC[i] <- ids[other]
      wsel[i] <- ew[e]
    }
  }
  role <- ifelse(node_names %in% edges_reduced$Leader, "leader",
                 ifelse(node_names %in% edges_reduced$follower, "follower", NA_character_))
  sil_df <- data.frame(name = node_names, sil_width = sil, carac = ids,
                       value = values, value2 = value2, wsel = wsel,
                       role = role, neighbor_name = neighbor_name,
                       neighborC = neighborC, stringsAsFactors = FALSE)

  clusters <- sort(unique(ids[!is.na(ids)]))
  cluster_q <- function(weights) {
    ans <- setNames(numeric(length(clusters)), as.character(clusters))
    if (!length(weights) || sum(weights) <= 0) return(ans)
    ep <- igraph::ends(consistent, igraph::E(consistent), names = FALSE)
    m <- sum(weights)
    degree_weight <- igraph::strength(consistent, weights = weights)
    for (cl in clusters) {
      internal <- sum(weights[ids[ep[, 1]] == cl & ids[ep[, 2]] == cl])
      total_degree <- sum(degree_weight[ids == cl])
      ans[as.character(cl)] <- internal / m - (total_degree / (2 * m))^2
    }
    ans
  }
  qw <- cluster_q(igraph::E(consistent)$weight)
  qu <- cluster_q(rep(1, igraph::ecount(consistent)))
  results <- data.frame(
    Cluster = c("OVERALL", paste0("C", clusters)),
    SS = c(mean(sil), vapply(clusters, function(cl) mean(sil[ids == cl]), numeric(1))),
    Qw = c(sum(qw), unname(qw)), Qu = c(sum(qu), unname(qu)),
    stringsAsFactors = FALSE
  )
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  render_panel(sil_df = sil_df, nodes0 = plot_nodes, results = results,
               nodes = plot_nodes, top_n = n, font_scale = font_scale,
               show_cluster_aac = FALSE, footer_label = "")
}

network_centrality <- function(g, flca_membership) {
  n <- igraph::vcount(g)
  node_names <- igraph::V(g)$name
  value <- suppressWarnings(as.numeric(igraph::V(g)$value))
  value[!is.finite(value)] <- 0
  weight <- if (igraph::ecount(g)) pmax(igraph::E(g)$weight, 1e-9) else numeric(0)
  data.frame(
    name = node_names,
    cluster = as.integer(flca_membership[match(node_names, names(flca_membership))]),
    value = value,
    degree = igraph::degree(g),
    strength = igraph::strength(g, weights = weight),
    betweenness = if (igraph::ecount(g))
      igraph::betweenness(g, directed = FALSE, weights = 1 / weight,
                         normalized = TRUE) else rep(0, n),
    stringsAsFactors = FALSE
  )
}

bridge_links <- function(g, flca_membership) {
  if (!igraph::ecount(g)) return(data.frame(Node1 = character(), Node2 = character(),
                                             WCD = numeric(), Cluster1 = integer(),
                                             Cluster2 = integer()))
  ep <- igraph::ends(g, igraph::E(g), names = FALSE)
  node_names <- igraph::V(g)$name
  ids <- as.integer(flca_membership[match(node_names, names(flca_membership))])
  keep <- ids[ep[, 1]] != ids[ep[, 2]]
  keep[is.na(keep)] <- FALSE
  out <- data.frame(Node1 = node_names[ep[keep, 1]],
                    Node2 = node_names[ep[keep, 2]],
                    WCD = igraph::E(g)$weight[keep],
                    Cluster1 = ids[ep[keep, 1]], Cluster2 = ids[ep[keep, 2]],
                    stringsAsFactors = FALSE)
  out[order(-out$WCD, out$Node1, out$Node2), , drop = FALSE]
}

plot_weight_heatmap <- function(g, flca_membership, font_scale = 1) {
  n <- igraph::vcount(g)
  if (!n) { plot.new(); text(.5, .5, "No network"); return(invisible()) }
  names <- igraph::V(g)$name
  values <- suppressWarnings(as.numeric(igraph::V(g)$value))
  values[!is.finite(values)] <- 0
  ids <- as.integer(flca_membership[match(names, names(flca_membership))])
  ord <- order(ids, -values, names)
  w <- as.matrix(igraph::as_adjacency_matrix(g, attr = "weight", sparse = FALSE))
  w[!is.finite(w)] <- 0
  cols <- grDevices::colorRampPalette(c("#FFFFFF", "#BFDBFE", "#2563EB", "#1E3A8A"))(100)
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(11, 11, 4.5, 2), xpd = FALSE)
  z <- w[ord, rev(ord), drop = FALSE]
  image(seq_len(n), seq_len(n), z, col = cols,
        zlim = c(0, max(1e-9, w)), axes = FALSE,
        xlab = "Nodes ordered by FLCA cluster", ylab = "Nodes ordered by FLCA cluster")
  axis(1, at = seq_len(n), labels = names[ord], las = 2, cex.axis = .68 * font_scale)
  axis(2, at = seq_len(n), labels = names[rev(ord)], las = 2,
       cex.axis = .68 * font_scale)
  box()
  if (n <= 30L) {
    for (i in seq_len(n)) for (j in seq_len(n)) {
      if (z[i, j] > 0) text(i, j, format(round(z[i, j], 1), trim = TRUE),
                          cex = .52 * font_scale,
                          col = if (z[i, j] > max(w) * .5) "white" else "#0F172A")
    }
  }
  title(main = "Weighted adjacency heatmap (full graph WCD)", cex.main = font_scale)
  mtext("Darker cells and larger numbers indicate stronger node pairs",
        side = 3, line = .3, cex = .72 * font_scale)
}

plot_centrality_chart <- function(metrics, font_scale = 1) {
  if (!nrow(metrics)) { plot.new(); text(.5, .5, "No nodes"); return(invisible()) }
  cols <- pale_cluster_colors(metrics$cluster)
  sz <- 1.1 + 2.1 * sqrt(pmax(0, metrics$value) / max(1, metrics$value))
  xr <- range(metrics$degree) + c(-.6, .6)
  yr <- range(metrics$strength)
  yr <- yr + c(-1, 1) * max(.5, diff(yr) * .08)
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(5, 5.5, 4.5, 2), cex.axis = font_scale, cex.lab = font_scale)
  plot(metrics$degree, metrics$strength, type = "n", xlim = xr, ylim = yr,
       xlab = "Degree (number of connected nodes)",
       ylab = "Strength (sum of WCD)",
       main = "Centrality profile (full graph)", cex.main = font_scale,
       panel.first = grid(col = "#E2E8F0"))
  points(metrics$degree, metrics$strength, pch = 21, bg = cols,
         col = "#334155", cex = sz)
  label_idx <- head(order(-metrics$betweenness, -metrics$strength, metrics$name), 8L)
  text(metrics$degree[label_idx], metrics$strength[label_idx],
       labels = metrics$name[label_idx],
       pos = rep(c(3, 1, 2, 4), length.out = length(label_idx)), offset = 1.0,
       cex = .74 * font_scale, font = 2, col = "#0F172A")
  mtext("Bubble area follows node value; labels show the top eight by weighted betweenness",
        side = 3, line = .3, cex = .72 * font_scale)
}

plot_bridge_network <- function(g, flca_membership, font_scale = 1) {
  if (!igraph::vcount(g)) { plot.new(); text(.5, .5, "No network"); return(invisible()) }
  node_names <- igraph::V(g)$name
  ids <- as.integer(flca_membership[match(node_names, names(flca_membership))])
  ep <- if (igraph::ecount(g)) igraph::ends(g, igraph::E(g), names = FALSE) else matrix(integer(0), ncol = 2)
  cross <- if (nrow(ep)) ids[ep[, 1]] != ids[ep[, 2]] else logical(0)
  cross[is.na(cross)] <- FALSE
  values <- suppressWarnings(as.numeric(igraph::V(g)$value))
  values[!is.finite(values)] <- 0
  bridge_nodes <- if (any(cross)) unique(as.vector(ep[cross, , drop = FALSE])) else integer(0)
  labeled <- bridge_nodes
  node_labels <- rep(NA_character_, igraph::vcount(g))
  node_labels[labeled] <- node_names[labeled]
  weights <- if (igraph::ecount(g)) igraph::E(g)$weight else numeric(0)
  set.seed(123)
  lay <- igraph::layout_with_fr(g, weights = weights)
  oldpar <- par(no.readonly = TRUE); on.exit(par(oldpar), add = TRUE)
  par(mar = c(2, 2, 5, 2))
  plot(g, layout = lay, vertex.color = pale_cluster_colors(ids),
       vertex.size = 12 + 15 * sqrt(pmax(0, values) / max(1, values)),
       vertex.label = node_labels, vertex.label.cex = .74 * font_scale,
       vertex.label.font = 2, vertex.label.dist = 1.05,
       vertex.label.degree = -pi / 2,
       vertex.frame.color = "#475569",
       edge.color = ifelse(cross, "#F97316", "#CBD5E1"),
       edge.width = if (length(weights)) 1 + 3 * sqrt(weights / max(weights)) else numeric(0),
       main = "Bridge links between FLCA clusters", cex.main = font_scale)
  title(sub = sprintf("%d cross-cluster links (orange) of %d full-graph links; orange WCD sum = %.2f",
                      sum(cross), length(cross), sum(weights[cross])),
        cex.sub = .82 * font_scale)
}

# -----------------------------
# UI
# -----------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML("\n    body { background:#fafafa; }\n    .box { background:white; border:1px solid #ddd; border-radius:12px; padding:14px; margin-bottom:14px; }\n    .note { color:#666; font-size:13px; }\n    .effect-banner { padding:10px 14px; margin:10px 0 14px; border:1px solid #FCD34D; border-radius:8px; background:#FFFBEB; color:#78350F; font-size:15px; font-weight:600; }\n    .flca-rules { color:#B91C1C; border-color:#FECACA; background:#FFF7F7; }\n    .flca-rules li { margin:10px 0; font-size:16px; line-height:1.45; }\n    .flca-rules .rule-note { font-size:13px; }\n    textarea { font-family: Consolas, 'Courier New', monospace; }\n  "))),
  titlePanel("FLCA and Community Clustering Comparison"),
  sidebarLayout(
    sidebarPanel(
      div(class = "box",
          radioButtons("input_mode", "Input mode", c("Use demo text" = "demo", "Upload CSV files" = "upload"), selected = "demo"),
          conditionalPanel("input.input_mode == 'upload'",
                           radioButtons("upload_format", "CSV format",
                                        c("Keyword rows or station pairs (CSV/R)" = "coword",
                                          "Name + numeric observations (Lin's CCC)" = "ccc",
                                          "Separate nodes and edges CSVs" = "network"),
                                        selected = "coword")),
          conditionalPanel("input.input_mode == 'upload' && input.upload_format == 'coword'",
                           fileInput("coword_file", "Keyword CSV, TaipeiMRT.csv, or TaipeiMRT.R", accept = c(".csv", ".txt", ".tsv", ".R")),
                           numericInput("coword_limit", "Top keywords or stations", value = 30,
                                        min = 2, max = 500, step = 1),
                           p(class = "note", "A1/A2 station-pair files retain their supplied links (WCD defaults to 1); node value is total incident WCD. TaipeiMRT.R contributes its quoted coword_text without running R code. For keyword matrices, each row is one record and WCD counts shared records. UTF-8 and CP950/Big5 are supported."),
                           numericInput("lda_top_n", "LDA/TAAA tree nodes", value = 23,
                                        min = 20, max = 23, step = 1),
                           actionButton("run_lda", "Run LDA/TAAA", class = "btn-danger"),
                           p(class = "note", "Builds LDA and FLCA phrase themes, then assigns articles by TAAA for each method."),
                           textOutput("lda_status")),
          conditionalPanel("input.input_mode == 'upload' && input.upload_format == 'ccc'",
                           fileInput("ccc_file", "Value matrix CSV (name, observation 1, observation 2, ...)", accept = ".csv"),
                           downloadButton("download_10meterwomen", "Download 10-meter women sample CSV"),
                           numericInput("ccc_limit", "Top nodes by mean value", value = 20,
                                        min = 2, max = 100, step = 1),
                           uiOutput("ccc_gene_group_ui"),
                           p(class = "note", "Lin's CCC combines correlation and agreement in level. Positive CCC becomes edge WCD; nonpositive finite CCC is retained as a minimal 0.001 link. Node value and value2 are the mean observation. Profile is ignored. For gene cluster files, gene rows are nodes within one log10P group; logFC and the final four summary columns are omitted.")),
          conditionalPanel("input.input_mode == 'upload' && input.upload_format == 'network'",
                           fileInput("nodes_file", "Optional nodes CSV: name,value,value2,carac", accept = ".csv"),
                           fileInput("edges_file", "Required edges CSV: Leader,follower,WCD or equivalent", accept = ".csv")),
          conditionalPanel("input.input_mode == 'demo'",
                           tags$label("Optional Nodes CSV — leave blank to auto-generate from edges"),
                           textAreaInput("nodes_txt", NULL, value = default_nodes_txt, rows = 10, width = "100%"),
                           tags$label("Edges CSV — headers optional; first 2 columns=endpoints, 3rd=weight"),
                           textAreaInput("edges_txt", NULL, value = default_edges_txt, rows = 10, width = "100%")),
          numericInput("target_k", "Target k for independent components", value = 4, min = 2, max = 20, step = 1),
          tags$hr(),
          sliderInput("plot_font_scale", "Plot font size scale", min = 0.6, max = 1.8,
                      value = 1.0, step = 0.1),
          h4("Kano wing settings"),
          numericInput("kano_shift", "Shift (wing gap)", value = 1.3, min = 0.05, max = 5, step = 0.1),
          numericInput("kano_spread", "Spread", value = 3.2, min = 0.1, max = 10, step = 0.1),
          numericInput("kano_k", "k (transition sharpness)", value = 2.5, min = 0.1, max = 10, step = 0.1),
          actionButton("run", "Run analysis", class = "btn-primary")
      ),
      div(class = "box note",
          "Upload a keyword CSV, a name-plus-numeric value matrix for Lin's CCC, or separate nodes and edges CSVs. Generated nodes and edges appear in the Data tab and can be downloaded.")
    ),
    mainPanel(
      tabsetPanel(id = "result_tabs", selected = "Data",
        tabPanel("FLCA Rules", br(),
                 div(class = "box flca-rules",
                     h3("FLCA rules"),
                     tags$ol(
                       tags$li(tags$strong("Sampling. "),
                               "Run FLCA on eligible nodes first; then select the displayed Top 20 by value, or balance leaders and followers across clusters."),
                       tags$li(tags$strong("Cluster leader. "),
                               "A leader has at least two retained followers. The highest-value node is also kept as a leader."),
                       tags$li(tags$strong("Junction. "),
                               "Mark a leader's branch point when it connects to at least two followers."),
                       tags$li(tags$strong("Strongest link. "),
                               "Each follower keeps only its strongest WCD link to one leader; ties use leader value, then name.")
                     ),
                     p(class = "rule-note", "Reference: flca_ms_sil_module.R. This app currently computes a simplified max-link FLCA graph; its displayed clusters do not enforce every reference-module rule."))),
        tabPanel("Data", br(), div(class = "box", h4("Effect size"), textOutput("effect_summary")), div(class = "box", h4("Nodes used in analysis"), downloadButton("download_nodes", "Download generated/cleaned nodes CSV"), DTOutput("tbl_nodes")), div(class = "box", h4("Edges used in analysis"), downloadButton("download_edges_clean", "Download cleaned edges CSV"), DTOutput("tbl_edges"))),
        tabPanel("LDA + TAAA", br(),
                 div(class = "box",
                     p(class = "note", "LDA and FLCA each group all phrases from the uploaded keyword rows. FLCA uses phrase co-occurrence counts and the strongest-link cluster rule. TAAA then assigns each article by its phrases' topic votes; phrase frequency resolves ties. Each tree displays up to 23 nodes."),
                     textOutput("lda_tab_status")),
                 div(class = "box", h4("Mean coherence by topic count"),
                     p(class = "note", "Each k from 2 through 6 is fitted three times. The highest mean UMass coherence selects k; the best successful fit at that k supplies the topic assignments."),
                     DTOutput("tbl_lda_coherence_scores")),
                 div(class = "box", h4("Coherence by simulation run"),
                     DTOutput("tbl_lda_coherence_runs")),
                 div(class = "box", h4("LDA phrase-topic dendrogram"),
                     downloadButton("download_lda_phrase_png", "Download LDA phrase tree PNG"),
                     uiOutput("lda_phrase_tree_ui")),
                 div(class = "box", h4("LDA topic distribution by phrase"),
                     DTOutput("tbl_lda_topic_phrases")),
                 div(class = "box", h4("LDA-type TAAA article-topic dendrogram"),
                     downloadButton("download_lda_tree_png", "Download TAAA article tree PNG"),
                     uiOutput("lda_tree_ui")),
                 div(class = "box", h4("LDA-type TAAA topic distribution by article"), DTOutput("tbl_lda_topics")),
                 div(class = "box", h4("LDA phrase assignments"), DTOutput("tbl_lda_phrases")),
                 div(class = "box", h4("LDA-type TAAA article assignments"), DTOutput("tbl_lda_articles")),
                 div(class = "box", h4("FLCA phrase-topic dendrogram"),
                     downloadButton("download_flca_phrase_png", "Download FLCA phrase tree PNG"),
                     uiOutput("flca_phrase_tree_ui")),
                 div(class = "box", h4("FLCA topic distribution by phrase"),
                     DTOutput("tbl_flca_topic_phrases")),
                 div(class = "box", h4("FLCA-type TAAA article-topic dendrogram"),
                     downloadButton("download_flca_tree_png", "Download FLCA TAAA tree PNG"),
                     uiOutput("flca_tree_ui")),
                 div(class = "box", h4("FLCA-type TAAA topic distribution by article"),
                     DTOutput("tbl_flca_topics")),
                 div(class = "box", h4("FLCA phrase assignments"), DTOutput("tbl_flca_phrases")),
                 div(class = "box", h4("FLCA-type TAAA article assignments"),
                     DTOutput("tbl_flca_articles")),
                 div(class = "box", h4("Why the topic counts differ"),
                     textOutput("topic_count_explanation"),
                     p(class = "note", "LDA compares k = 2 through 6 (or fewer when the data is small) and selects the k with the highest mean UMass coherence across repeated fits. FLCA has no preset cluster count: each distinct phrase starts as a node, and clusters are the connected groups after retaining strongest eligible co-occurrence links. Separate or weakly connected phrase groups can therefore produce more FLCA clusters. TAAA assigns articles to the existing topics; it does not set either topic count."))),
        tabPanel("Full Network", br(), div(class = "box", plotOutput("plot_full", height = "720px"))),
        tabPanel("Weighted Heatmap", br(),
                 div(class = "box", p(class = "note", "Full-graph weighted adjacency matrix ordered by FLCA cluster, then node value. Each cell is the WCD of a node pair; zero means no observed link."),
                     plotOutput("plot_weight_heatmap", height = "1000px"))),
        tabPanel("Centrality", br(),
                 div(class = "box", p(class = "note", "Full-graph degree versus weighted strength. Betweenness treats larger WCD as a shorter distance (1/WCD); bubble area follows node value."),
                     plotOutput("plot_centrality", height = "720px")),
                 div(class = "box", h4("Node centrality metrics"),
                     downloadButton("download_centrality", "Download centrality CSV"),
                     DTOutput("tbl_centrality"))),
        tabPanel("Bridges", br(),
                 div(class = "box", p(class = "note", "Full-graph links joining different FLCA clusters are orange; links within a cluster are grey. Node colors retain the C1-C8 palette. Bridge endpoints are labeled."),
                     plotOutput("plot_bridges", height = "800px")),
                 div(class = "box", h4("Cross-cluster links"), DTOutput("tbl_bridges"))),
        tabPanel("FLCA Reduced", br(), div(class = "box", plotOutput("plot_flca", height = "720px")), div(class = "box", h4("Reduced edges"), DTOutput("tbl_reduced"))),
        tabPanel("FLCA Dendrogram", br(),
                 div(class = "box", style = "overflow-x:auto;",
                     p(class = "note", "Dendrogram layout: all node bubbles align in one column, with names and values to their right. Red lines mark component roots; grey branches show retained WCD links, and dashed guides separate disconnected groups."),
                     plotOutput("plot_flca_dendrogram", width = "1600px", height = "1050px"))),
        tabPanel("Horizontal Tree", br(),
                 div(class = "box", style = "overflow-x:auto;",
                     p(class = "note", "Left-to-right strongest-link tree. Purple X marks junctions; red branches lead into grey follower stems. Dashed grey guides join disconnected groups to the red backbone. Labels show node value in parentheses."),
                     plotOutput("plot_flca_tree", width = "1600px", height = "1050px"))),
        tabPanel("Tree plot", br(),
                 div(class = "box", style = "overflow-x:auto;",
                     p(class = "note", "Tree plot: hierarchy determines the layout, with higher-value nodes generally nearer the top. Node size and bold labels emphasize values; bubble colors show FLCA clusters and links show WCD."),
                     div(class = "effect-banner", strong("Effect size"), textOutput("tree_plot_effect")),
                     downloadButton("download_tree_pdf", "Download vector PDF"),
                     downloadButton("download_tree_png", "Download 300 dpi PNG"),
                     plotOutput("plot_flca_tree_vertical", width = "1800px", height = "1200px"))),
        tabPanel("Chord", br(),
                 div(class = "box", p(class = "note", "Chord ribbons use the reduced FLCA links and their WCD weights. Node colors follow FLCA cluster order C1 red, C2 blue, C3 yellow, and so on."),
                     plotOutput("plot_flca_chord", height = "850px"))),
        tabPanel("Sankey", br(),
                 div(class = "box", p(class = "note", "Reduced FLCA links retain the supplied direction: Leader on the left and follower on the right. Ribbon width is WCD; color follows FLCA cluster."),
                     plotOutput("plot_flca_sankey", height = "850px"))),
        tabPanel("SSplot", br(),
                 div(class = "box", p(class = "note", "SSplot panel for the reduced FLCA graph: node labels, silhouette bars, AAC, and cluster SS/Qw/Qu summaries. The red dashed line marks SS = 0.70."),
                     plotOutput("plot_flca_ssplot", height = "1200px"))),
        tabPanel("Kano", br(),
                 div(class = "box", p(class = "note", "Bubble area follows value; x and y are independently scaled value2 and value. Color follows supplied carac, or FLCA membership when carac is missing. The ten highest-value nodes are labeled; all nodes appear in the Data tab."),
                     plotOutput("plot_flca_kano", height = "1050px"))),
        tabPanel("Memberships", br(), div(class = "box", DTOutput("tbl_memberships")),
                 div(class = "box", downloadButton("download_memberships", "Download memberships CSV"))),
        tabPanel("Quality", br(), div(class = "box", DTOutput("tbl_quality")),
                 div(class = "box", downloadButton("download_quality", "Download quality CSV"))),
        tabPanel("Ranking", br(), div(class = "box", DTOutput("tbl_ranking")),
                 div(class = "box", downloadButton("download_ranking", "Download ranking CSV"))),
        tabPanel("Deploy Notes", br(), div(class = "box",
          h4("shinyapps.io deployment"),
          tags$pre("install.packages(c('shiny','DT','igraph','dplyr','tibble','readr','circlize'), type='binary')\n# For deployment, copy App4FLCAcompare.R as app.R in a dedicated app folder.\nrsconnect::deployApp(appDir='YOUR_DEDICATED_APP_FOLDER', appName='App4FLCAcompare', account='YOUR_ACCOUNT', server='shinyapps.io')"),
          p("Use a dedicated folder: this workspace also contains another app.R.")
        ))
      )
    )
  )
)

# -----------------------------
# Server
# -----------------------------
server <- function(input, output, session) {
  output$download_10meterwomen <- downloadHandler(
    filename = function() "10meterwomen.csv",
    content = function(file) {
      source <- file.path(getwd(), "10meterwomen.csv")
      if (!file.copy(source, file, overwrite = TRUE))
        stop("Could not copy the bundled 10meterwomen.csv sample.")
    },
    contentType = "text/csv"
  )

  output$ccc_gene_group_ui <- renderUI({
    if (!identical(input$input_mode, "upload") ||
        !identical(input$upload_format, "ccc") || is.null(input$ccc_file)) return(NULL)
    raw <- tryCatch(read_value_matrix_csv(input$ccc_file$datapath),
                    error = function(e) NULL)
    if (is.null(raw) || ncol(raw) < 3L ||
        !identical(names(raw)[1:3], c("Gene", "logFC", "log10P"))) return(NULL)
    groups <- sort(unique(suppressWarnings(as.numeric(raw$log10P))))
    groups <- groups[is.finite(groups)]
    if (!length(groups)) return(NULL)
    selectInput("ccc_gene_group", "Gene cluster log10P group",
                choices = as.character(groups), selected = as.character(groups[1L]))
  })

  input_data <- reactive({
    if (identical(input$input_mode, "upload")) {
      if (identical(input$upload_format, "coword")) {
        shiny::validate(shiny::need(!is.null(input$coword_file), "Upload a keyword or station-pair file first."))
        coword <- read_coword_file(input$coword_file$datapath, input$coword_limit,
                                   input$coword_file$name)
        nodes <- coword$nodes
        edges <- coword$edges
        data_kind <- "count"
      } else if (identical(input$upload_format, "ccc")) {
        shiny::validate(shiny::need(!is.null(input$ccc_file), "Upload a value matrix CSV first."))
        ccc <- read_ccc_file(input$ccc_file$datapath, input$ccc_limit,
                             input$ccc_gene_group)
        nodes <- ccc$nodes
        edges <- ccc$edges
        data_kind <- "value"
      } else {
        shiny::validate(shiny::need(!is.null(input$edges_file), "Upload edges CSV first. Nodes CSV is optional."))
        edges_raw <- apply_header_if_present(read_table_flexible_file(input$edges_file$datapath), type = "edges")
        edges <- clean_edges(edges_raw)
        if (!is.null(input$nodes_file)) {
          nodes_raw <- apply_header_if_present(read_table_flexible_file(input$nodes_file$datapath), type = "nodes")
          nodes <- clean_nodes(nodes_raw, edges = edges)
        } else {
          nodes <- clean_nodes(NULL, edges = edges)
        }
        data_kind <- "count"
      }
    } else {
      edges_raw <- apply_header_if_present(read_table_flexible_text(input$edges_txt), type = "edges")
      edges <- clean_edges(edges_raw)
      nodes_txt <- trimws(input$nodes_txt)
      if (nzchar(nodes_txt)) {
        nodes_raw <- apply_header_if_present(read_table_flexible_text(nodes_txt), type = "nodes")
        nodes <- clean_nodes(nodes_raw, edges = edges)
      } else {
        nodes <- clean_nodes(NULL, edges = edges)
      }
      data_kind <- "count"
    }
    shiny::validate(shiny::need(nrow(edges) > 0, "No valid edges were found after column transformation."))
    shiny::validate(shiny::need(nrow(nodes) > 0, "No valid nodes were available or generated."))
    list(nodes = nodes, edges = edges, data_kind = data_kind)
  })

  res <- eventReactive(input$run, {
    dat <- input_data()
    withProgress(message = "Running clustering analysis...", value = 0, {
      incProgress(0.2, detail = "Building full and reduced graphs")
      out <- analyze_all(dat$nodes, dat$edges, target_k = input$target_k)
      out$effect_label <- effect_summary(dat$nodes, dat$data_kind)
      out$data_kind <- dat$data_kind
      incProgress(1, detail = "Done")
      out
    })
  }, ignoreInit = FALSE)

  lda_result <- eventReactive(input$run_lda, {
    tryCatch({
      if (!identical(input$input_mode, "upload") ||
          !identical(input$upload_format, "coword") || is.null(input$coword_file))
        stop("Upload a keyword-row CSV in the Keyword rows or station pairs option first.")
      withProgress(message = "Running keyword LDA and TAAA...", value = 0, {
        rows <- read_lda_keyword_rows(input$coword_file$datapath,
                                      input$coword_file$name)
        incProgress(.2, detail = "Comparing 2 to 6 LDA topics")
        lda <- fit_keyword_row_lda(rows)
        incProgress(.5, detail = "Clustering phrases by FLCA and assigning articles")
        flca <- fit_keyword_row_flca(rows)
        incProgress(.7, detail = "Building LDA and FLCA topic trees")
        top_n <- suppressWarnings(as.integer(input$lda_top_n))
        if (length(top_n) != 1L || !is.finite(top_n)) top_n <- 23L
        top_n <- max(20L, min(23L, top_n))
        tree <- lda_article_tree(lda, max_articles = top_n)
        phrase_tree <- lda_phrase_tree(lda, max_phrases = top_n)
        flca_tree <- lda_article_tree(flca, max_articles = top_n)
        flca_phrase_tree <- lda_phrase_tree(flca, max_phrases = top_n)
        flca_tree$method <- "FLCA"
        flca_phrase_tree$method <- "FLCA"
        incProgress(1, detail = "Done")
        list(lda = lda, tree = tree, phrase_tree = phrase_tree,
             flca = flca, flca_tree = flca_tree,
             flca_phrase_tree = flca_phrase_tree)
      })
    }, error = function(e) e)
  }, ignoreInit = TRUE)

  observeEvent(input$run_lda, {
    z <- lda_result()
    updateTabsetPanel(session, "result_tabs", selected = "LDA + TAAA")
    if (inherits(z, "error"))
      showNotification(conditionMessage(z), type = "error", duration = NULL)
  }, ignoreInit = TRUE)

  lda_message <- function(z) {
    if (is.null(z)) return("Upload a keyword-row CSV, then click Run LDA/TAAA to compare LDA and FLCA themes.")
    if (inherits(z, "error")) return(conditionMessage(z))
    sprintf("%d LDA topics (UMass coherence %.3f) and %d FLCA clusters; %d article rows assigned by TAAA for each method. Trees show up to %d phrases or articles.",
            z$lda$selected_k, z$lda$coherence, nrow(z$flca$topics),
            nrow(z$lda$articles), max(nrow(z$phrase_tree$selected),
                                      nrow(z$flca_phrase_tree$selected)))
  }
  output$lda_status <- renderText(lda_message(lda_result()))
  output$lda_tab_status <- renderText(lda_message(lda_result()))
  output$topic_count_explanation <- renderText({
    z <- lda_result()
    if (is.null(z) || inherits(z, "error")) return("")
    sprintf("This run: LDA selected %d topics; FLCA formed %d phrase clusters.",
            z$lda$selected_k, nrow(z$flca$topics))
  })
  output$tbl_lda_coherence_scores <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$coherence_scores, rownames = FALSE,
              options = list(pageLength = 10, dom = "t", scrollX = TRUE))
  })
  output$tbl_lda_coherence_runs <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$coherence_runs, rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE))
  })
  output$lda_phrase_tree_ui <- renderUI({
    z <- lda_result()
    if (is.null(z) || inherits(z, "error")) return(NULL)
    plotOutput("plot_lda_phrase_tree", width = "1200px",
               height = paste0(max(650L, 67L * nrow(z$phrase_tree$selected)), "px"))
  })
  output$plot_lda_phrase_tree <- renderPlot({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    plot_lda_article_tree(z$phrase_tree, z$lda$topics,
                          font_scale = input$plot_font_scale)
  }, res = 110)
  output$lda_tree_ui <- renderUI({
    z <- lda_result()
    if (is.null(z) || inherits(z, "error")) return(NULL)
    plotOutput("plot_lda_tree", width = "1200px",
               height = paste0(max(650L, 67L * nrow(z$tree$selected)), "px"))
  })
  output$plot_lda_tree <- renderPlot({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    plot_lda_article_tree(z$tree, z$lda$topics,
                          font_scale = input$plot_font_scale)
  }, res = 110)
  output$tbl_lda_topics <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$topics, rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE))
  })
  output$tbl_lda_topic_phrases <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$topic_phrases, rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE))
  })
  output$tbl_lda_phrases <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$phrases, rownames = FALSE,
              options = list(pageLength = 20, scrollX = TRUE))
  })
  output$tbl_lda_articles <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$lda$articles, rownames = FALSE,
              options = list(pageLength = 23, scrollX = TRUE))
  })
  output$flca_phrase_tree_ui <- renderUI({
    z <- lda_result()
    if (is.null(z) || inherits(z, "error")) return(NULL)
    plotOutput("plot_flca_phrase_tree", width = "1200px",
               height = paste0(max(650L, 67L * nrow(z$flca_phrase_tree$selected)), "px"))
  })
  output$plot_flca_phrase_tree <- renderPlot({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    plot_lda_article_tree(z$flca_phrase_tree, z$flca$topics,
                          font_scale = input$plot_font_scale)
  }, res = 110)
  output$flca_tree_ui <- renderUI({
    z <- lda_result()
    if (is.null(z) || inherits(z, "error")) return(NULL)
    plotOutput("plot_flca_taaa_tree", width = "1200px",
               height = paste0(max(650L, 67L * nrow(z$flca_tree$selected)), "px"))
  })
  output$plot_flca_taaa_tree <- renderPlot({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    plot_lda_article_tree(z$flca_tree, z$flca$topics,
                          font_scale = input$plot_font_scale)
  }, res = 110)
  output$tbl_flca_topic_phrases <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$flca$topic_phrases, rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE))
  })
  output$tbl_flca_topics <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$flca$topics, rownames = FALSE,
              options = list(pageLength = 10, scrollX = TRUE))
  })
  output$tbl_flca_phrases <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$flca$phrases, rownames = FALSE,
              options = list(pageLength = 20, scrollX = TRUE))
  })
  output$tbl_flca_articles <- renderDT({
    z <- lda_result()
    req(z)
    shiny::validate(shiny::need(!inherits(z, "error"), lda_message(z)))
    datatable(z$flca$articles, rownames = FALSE,
              options = list(pageLength = 23, scrollX = TRUE))
  })
  output$download_lda_tree_png <- downloadHandler(
    filename = function() "lda_topic_article_dendrogram.png",
    content = function(file) {
      z <- lda_result()
      req(z, !inherits(z, "error"))
      grDevices::png(file, width = 2400, height = 3200, res = 240,
                     type = "cairo", bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_lda_article_tree(z$tree, z$lda$topics,
                            font_scale = input$plot_font_scale)
    }, contentType = "image/png"
  )
  output$download_lda_phrase_png <- downloadHandler(
    filename = function() "lda_phrase_topic_dendrogram.png",
    content = function(file) {
      z <- lda_result()
      req(z, !inherits(z, "error"))
      grDevices::png(file, width = 2400, height = 3200, res = 240,
                     type = "cairo", bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_lda_article_tree(z$phrase_tree, z$lda$topics,
                            font_scale = input$plot_font_scale)
    }, contentType = "image/png"
  )
  output$download_flca_tree_png <- downloadHandler(
    filename = function() "flca_taaa_article_topic_dendrogram.png",
    content = function(file) {
      z <- lda_result()
      req(z, !inherits(z, "error"))
      grDevices::png(file, width = 2400, height = 3200, res = 240,
                     type = "cairo", bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_lda_article_tree(z$flca_tree, z$flca$topics,
                            font_scale = input$plot_font_scale)
    }, contentType = "image/png"
  )
  output$download_flca_phrase_png <- downloadHandler(
    filename = function() "flca_phrase_topic_dendrogram.png",
    content = function(file) {
      z <- lda_result()
      req(z, !inherits(z, "error"))
      grDevices::png(file, width = 2400, height = 3200, res = 240,
                     type = "cairo", bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_lda_article_tree(z$flca_phrase_tree, z$flca$topics,
                            font_scale = input$plot_font_scale)
    }, contentType = "image/png"
  )

  output$tbl_nodes <- renderDT({ req(res()); datatable(res()$nodes, options = list(scrollX = TRUE, pageLength = 20)) })
  output$effect_summary <- renderText({ req(res()); res()$effect_label })
  output$tree_plot_effect <- renderText({ req(res()); res()$effect_label })
  output$tbl_edges <- renderDT({ req(res()); datatable(res()$edges, options = list(scrollX = TRUE, pageLength = 20)) })
  output$tbl_reduced <- renderDT({ req(res()); datatable(res()$edges_reduced, options = list(scrollX = TRUE, pageLength = 20)) })

  output$download_nodes <- downloadHandler(
    filename = function() paste0("generated_nodes_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(res()$nodes, file),
    contentType = "text/csv"
  )
  output$download_edges_clean <- downloadHandler(
    filename = function() paste0("cleaned_edges_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(res()$edges, file),
    contentType = "text/csv"
  )

  output$plot_full <- renderPlot({
    req(res())
    plot_graph(res()$g_full, res()$memberships_df$FLCA,
               "Full graph colored by FLCA membership", font_scale = input$plot_font_scale)
  })

  centrality_data <- reactive({
    req(res())
    network_centrality(res()$g_full, res()$flca_carac)
  })

  output$plot_weight_heatmap <- renderPlot({
    req(res())
    plot_weight_heatmap(res()$g_full, res()$flca_carac,
                        font_scale = input$plot_font_scale)
  })

  output$plot_centrality <- renderPlot({
    plot_centrality_chart(centrality_data(), font_scale = input$plot_font_scale)
  })
  output$tbl_centrality <- renderDT({
    datatable(centrality_data()[order(-centrality_data()$betweenness,
                                       -centrality_data()$strength), ],
              options = list(scrollX = TRUE, pageLength = 20))
  })
  output$download_centrality <- downloadHandler(
    filename = function() paste0("network_centrality_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(centrality_data(), file),
    contentType = "text/csv"
  )

  output$plot_bridges <- renderPlot({
    req(res())
    plot_bridge_network(res()$g_full, res()$flca_carac,
                        font_scale = input$plot_font_scale)
  })
  output$tbl_bridges <- renderDT({
    req(res())
    datatable(bridge_links(res()$g_full, res()$flca_carac),
              options = list(scrollX = TRUE, pageLength = 20))
  })

  output$plot_flca <- renderPlot({
    req(res())
    memb <- as.integer(res()$flca_carac[V(res()$g_flca)$name])
    plot_graph(res()$g_flca, memb, "FLCA max-link reduced graph",
               font_scale = input$plot_font_scale)
  })

  output$plot_flca_dendrogram <- renderPlot({
    req(res())
    plot_flca_dendrogram(res()$g_flca, res()$flca_carac,
                         font_scale = input$plot_font_scale,
                         effect_label = res()$effect_label)
  })

  output$plot_flca_tree <- renderPlot({
    req(res())
    plot_flca_tree_horizontal(res()$g_flca, res()$flca_carac,
                              font_scale = input$plot_font_scale,
                              effect_label = res()$effect_label)
  })

  output$plot_flca_tree_vertical <- renderPlot({
    req(res())
    plot_flca_tree_vertical(res()$g_flca, res()$flca_carac,
                            font_scale = input$plot_font_scale,
                            effect_label = res()$effect_label)
  })

  output$download_tree_pdf <- downloadHandler(
    filename = function() "flca_tree_plot.pdf",
    content = function(file) {
      req(res())
      grDevices::cairo_pdf(file, width = 12, height = 8, onefile = FALSE)
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_flca_tree_vertical(res()$g_flca, res()$flca_carac,
                              font_scale = input$plot_font_scale,
                              effect_label = res()$effect_label)
    }
  )
  output$download_tree_png <- downloadHandler(
    filename = function() "flca_tree_plot_300dpi.png",
    content = function(file) {
      req(res())
      grDevices::png(file, width = 3600, height = 2400, res = 300,
                     type = "cairo", bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      plot_flca_tree_vertical(res()$g_flca, res()$flca_carac,
                              font_scale = input$plot_font_scale,
                              effect_label = res()$effect_label)
    }
  )

  output$plot_flca_chord <- renderPlot({
    req(res())
    plot_flca_chord(res()$edges_reduced, res()$flca_carac,
                    font_scale = input$plot_font_scale)
  })

  output$plot_flca_sankey <- renderPlot({
    req(res())
    plot_flca_sankey(res()$edges_reduced, res()$vertex_df,
                     res()$flca_carac, font_scale = input$plot_font_scale)
  })

  output$plot_flca_ssplot <- renderPlot({
    req(res())
    plot_flca_ssplot(res()$g_flca, res()$flca_carac, res()$edges_reduced,
                     font_scale = input$plot_font_scale)
  })

  output$plot_flca_kano <- renderPlot({
    req(res())
    plot_flca_kano(res()$nodes, res()$flca_carac,
                   shift = input$kano_shift, spread = input$kano_spread,
                   k = input$kano_k, font_scale = input$plot_font_scale,
                   data_kind = res()$data_kind,
                   effect_label = res()$effect_label)
  })

  output$tbl_memberships <- renderDT({ req(res()); datatable(res()$memberships_df, options = list(scrollX = TRUE, pageLength = 20)) })
  output$tbl_quality <- renderDT({ req(res()); datatable(res()$quality_df, options = list(scrollX = TRUE, pageLength = 20)) })
  output$tbl_ranking <- renderDT({ req(res()); datatable(res()$ranking_df, options = list(scrollX = TRUE, pageLength = 20)) })

  output$download_memberships <- downloadHandler(
    filename = function() paste0("clustering_memberships_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(res()$memberships_df, file),
    contentType = "text/csv"
  )
  output$download_quality <- downloadHandler(
    filename = function() paste0("clustering_quality_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(res()$quality_df, file),
    contentType = "text/csv"
  )
  output$download_ranking <- downloadHandler(
    filename = function() paste0("clustering_ranking_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(res()$ranking_df, file),
    contentType = "text/csv"
  )
}

shinyApp(ui, server)

 

 
