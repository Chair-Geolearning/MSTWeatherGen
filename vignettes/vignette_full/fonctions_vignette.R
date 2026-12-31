# =============================================================================
# fonctions_vignette.R  — STANDALONE VERSION
# Toutes les fonctions nécessaires pour lancer la vignette sans le package.
# Usage : source("NSMuST.R"); source("fonctions_vignette.R")
# Dépendances R : ggplot2, ggpubr, patchwork
# =============================================================================


# ─────────────────────────────────────────────────────────────────────────────
# A. CONSTANTES D'INDEX DES PARAMÈTRES  (depuis parameters.R, branch 89/PR-93)
# ─────────────────────────────────────────────────────────────────────────────
.a       <- 1
.b       <- 2
.c       <- 3
.d       <- 4
.e       <- 5
.Ai      <- 6
.Aj      <- 7
.aii     <- 8   # portée Matérn variable i
.ajj     <- 9   # portée Matérn variable j
.nuii    <- 10  # lissage Matérn variable i
.nujj    <- 11  # lissage Matérn variable j
.rho1ij  <- 12  # corrélation temporelle pure
.r2ii    <- 13  # décroissance exp. spatio-temporelle variable i
.r2jj    <- 14  # décroissance exp. spatio-temporelle variable j
.r1ii    <- 15  # décroissance exp. temporelle variable i
.r1jj    <- 16
.rho2ij  <- 17
.rho1ii  <- 18  # only used for boundaries and init values


# ─────────────────────────────────────────────────────────────────────────────
# B. setCores  (depuis MSTWeatherGen-package.R, branch 89/PR-93)
#    Version simplifiée sans dépendance à l'environnement du package.
# ─────────────────────────────────────────────────────────────────────────────
.standalone_cores <- new.env(parent = emptyenv())
.standalone_cores$nbcores <- 1L

setCores <- function(n = NULL) {
  total_cores <- parallel::detectCores()
  if (is.na(total_cores)) total_cores <- 1L
  if (is.null(n)) {
    .standalone_cores$nbcores <- 1L
    message("Number of cores set to 1 (standalone mode). Use setCores(n) to change.")
  } else {
    n <- max(1L, as.integer(n))
    if (n > total_cores) {
      warning("Requested ", n, " cores but only ", total_cores, " available.")
      n <- total_cores
    }
    .standalone_cores$nbcores <- n
    message("Number of cores set to ", n, " out of ", total_cores, " available.")
  }
  invisible(.standalone_cores$nbcores)
}

getCores <- function() .standalone_cores$nbcores


# ─────────────────────────────────────────────────────────────────────────────
# C. Matern  (depuis Covariance_and_loglikelihood.R, branch 89/PR-93)
# ─────────────────────────────────────────────────────────────────────────────
Matern <- function(h, r, v) {
  rt <- (2^(1 - v)) / gamma(v) * ((r * abs(h))^v) * besselK(r * abs(h), nu = v)
  rt[h == 0] <- 1
  return(rt)
}


# ─────────────────────────────────────────────────────────────────────────────
# D. generate_variable_index_pairs  (depuis GRF_helper_functions.R, branch 89/PR-93)
# ─────────────────────────────────────────────────────────────────────────────
generate_variable_index_pairs <- function(names) {
  u1 <- sapply(names, function(v1) sapply(names, function(v2) v1))
  u2 <- sapply(names, function(v1) sapply(names, function(v2) v2))
  ep <- data.frame(cbind(u1[!upper.tri(u1)], u2[!upper.tri(u2)]))
  names(ep) <- c("v1", "v2")
  ep <- rbind(ep[ep$v1 == ep$v2, ], ep[!ep$v1 == ep$v2, ])
  return(ep)
}


# ─────────────────────────────────────────────────────────────────────────────
# E. generate_temporal_index_pairs  (depuis GRF_helper_functions.R, branch 89/PR-93)
# ─────────────────────────────────────────────────────────────────────────────
generate_temporal_index_pairs <- function(wt_id, dates, tmax) {
  Ti <- lapply(0:tmax, function(i) {
    t1   <- intersect(wt_id - i, wt_id)
    t2   <- t1 + i
    if (length(t1) == 0) return(NULL)
    Ti_i <- cbind(t1, t2, i)
    diff <- dates[t2] - dates[t1]
    Ti_i <- Ti_i[!is.na(diff) & diff == i, , drop = FALSE]
  })
  Ti <- do.call(rbind, Ti)
  colnames(Ti) <- c("t1", "t2", "u")
  return(Ti)
}


# ─────────────────────────────────────────────────────────────────────────────
# F. spatial_distance_matrix  (depuis Other_helper_functions.R, branch 89/PR-93)
# ─────────────────────────────────────────────────────────────────────────────
spatial_distance_matrix <- function(coordinates, use_euclidean = TRUE) {
  if (!use_euclidean) {
    n  <- nrow(coordinates)
    ds <- function(i, j, coords) {
      # haversine en km
      lat1 <- coords[i, 2] * pi / 180; lat2 <- coords[j, 2] * pi / 180
      lon1 <- coords[i, 1] * pi / 180; lon2 <- coords[j, 1] * pi / 180
      a  <- sin((lat2 - lat1)/2)^2 + cos(lat1) * cos(lat2) * sin((lon2 - lon1)/2)^2
      2 * 6371 * asin(sqrt(a))
    }
    outer(seq_len(n), seq_len(n), function(i, j) mapply(ds, i, j, MoreArgs = list(coords = coordinates)))
  } else {
    as.matrix(stats::dist(coordinates))
  }
}



# ─────────────────────────────────────────────────────────────────────────────
# G. Loi de tirage de Xi pour SimulateParsimNS (remplace celles de NSMuST.R)
#    InvGamma(1, rate = xi_rate). Avec rate = 1 (NSMuST.R), la pondération
#    spec/pdf est de variance infinie dès que kappa_i < sqrt(2) : simulation
#    biaisée vers le bas et très bruitée. Il faut xi_rate < min(kappa_i^2)/2.
#    xi_rate est lu dans l'environnement global au moment de l'appel
#    (défini dans la vignette), 0.01 par défaut.
#    -> sourcer ce fichier APRÈS NSMuST.R. Le paquet invgamma n'est plus requis.
# ─────────────────────────────────────────────────────────────────────────────
.xi_rate   <- function() get0("xi_rate", envir = globalenv(), ifnotfound = 0.01)
SimulateXi <- function(n) 1 / stats::rgamma(n, shape = 1, rate = .xi_rate())
pdfXi      <- function(x) { b <- .xi_rate(); b * x^(-2) * exp(-b / x) }

# =============================================================================
# FONCTIONS ORIGINALES DE LA VIGNETTE
# =============================================================================

# ─────────────────────────────────────────────────────────────────────────────
# 1. SimulateParsimNS
# ─────────────────────────────────────────────────────────────────────────────
SimulateParsimNS <- function(L, ns, nt, p, params, spatial_coordinates, SpectralDensity,
                             parallelize = FALSE, n_cores = 2, batch_size = 100) {
  Sig1 <- SimulateGauIncrements(params)
  aniso_precomp_list <- lapply(params$anisotropies, precompute_aniso,
                               t_vals = params$t, spatial_coordinates = spatial_coordinates)
  aniso_5D       <- array(0, dim = c(p, nt, ns, 2, 2))
  det_array_all  <- array(0, dim = c(p, nt, ns))
  for (i in seq_len(p)) {
    aniso_list_t <- aniso_precomp_list[[i]]
    for (t_idx in seq_len(nt)) for (s_idx in seq_len(ns)) {
      AA <- aniso_list_t[[t_idx]][[s_idx]]
      aniso_5D[i, t_idx, s_idx, , ] <- AA
      det_array_all[i, t_idx, s_idx] <- det(AA)
    }
  }
  rm(aniso_precomp_list); gc()

  matern_precomp_list <- lapply(params$SpectralPars, precompute_matern_pars,
                                t_vals = params$t, spatial_coordinates = spatial_coordinates)
  nu_3D <- array(0, dim = c(p, nt, ns))
  r_3D  <- array(0, dim = c(p, nt, ns))
  for (i in seq_len(p)) {
    nu_3D[i, , ] <- matern_precomp_list[[i]]$nu
    r_3D[i,  , ] <- matern_precomp_list[[i]]$r
  }
  rm(matern_precomp_list); gc()

  SigmaFun_precomp <- precompute_sigma_fun(params$Sigma_fun, params$t, spatial_coordinates)
  SigmaFun_4D      <- array(0, dim = c(nt, ns, p, p))
  for (t_idx in seq_len(nt)) for (s_idx in seq_len(ns))
    SigmaFun_4D[t_idx, s_idx, , ] <- SigmaFun_precomp[[t_idx]][[s_idx]]
  rm(SigmaFun_precomp); gc()

  d   <- dim(spatial_coordinates)[2]
  cst <- (2 * sqrt(pi))^(-2)

  single_iteration <- function(iter) {
    Wl   <- matrix(Sig1 %*% rnorm(nt * p), nrow = nt, ncol = p, byrow = FALSE)
    Xil  <- SimulateXi(1); Vl <- rnorm(d); phil <- runif(1, 0, 2 * pi); Al <- rnorm(p)
    t_Vl_Vl  <- sqrt(sum(Vl^2)); temp_Wl <- (1 / sqrt(2)) * t_Vl_Vl * Wl
    omegal   <- sqrt(2 * Xil) * Vl; pdfXi_Xil <- pdfXi(Xil); x <- sqrt(2) * Vl
    pdfi     <- GaussianSpectralDensity(x, Sigma = diag(d))
    localZ   <- array(0, dim = c(nt, ns, p))
    temp     <- spatial_coordinates %*% omegal
    for (i_ in seq_len(p)) {
      spec_raw      <- SpectralDensity(Xil, nu_3D[i_, , ], r_3D[i_, , ])
      localSpec_mat <- spec_raw / pdfXi_Xil
      x1 <- x[1]; x2 <- x[2]
      quad_form <- x1^2 * aniso_5D[i_, , , , ][,,1,1] +
        2*x1*x2  * aniso_5D[i_, , , , ][,,1,2] +
        x2^2     * aniso_5D[i_, , , , ][,,2,2]
      det_array    <- matrix(det_array_all[i_, , ], nrow = nt, ncol = ns)
      gauss_mat    <- cst * sqrt(det_array) * exp(-quad_form / 4) / pdfi[1]
      scale_local_mat <- matrix(
        crossprod(Al, matrix(aperm(SigmaFun_4D[, , i_, ], c(3,1,2)), nrow = p)),
        nrow = nt, ncol = ns) * sqrt(localSpec_mat)
      cosarg_mat   <- temp_Wl[, i_] + matrix(temp[,1], nrow=nt, ncol=ns, byrow=TRUE) + phil
      localZ[,, i_] <- scale_local_mat * sqrt(gauss_mat) * cos(cosarg_mat)
    }
    localZ
  }

  if (!parallelize) {
    Z_accum <- array(0, dim = c(nt, ns, p))
    for (ell in seq_len(L)) {
      iter <- single_iteration(ell)
      if (all(!is.finite(iter))) { iter <- 0; L <- L - 1 }
      Z_accum <- Z_accum + iter
    }
    return(sqrt(2 / L) * Z_accum)
  } else {
    library(parallel)
    Z_accum     <- array(0, dim = c(nt, ns, p))
    valid_count <- 0
    for (batch in seq_len(ceiling(L / batch_size))) {
      idx     <- seq((batch-1)*batch_size+1, min(batch*batch_size, L))
      Z_batch <- mclapply(idx, single_iteration, mc.cores = n_cores)
      ok      <- sapply(Z_batch, function(x) all(is.finite(x)))
      for (ell in which(ok)) Z_accum <- Z_accum + Z_batch[[ell]]
      valid_count <- valid_count + sum(ok)
    }
    return(sqrt(2 / valid_count) * Z_accum)
  }
}

# ─────────────────────────────────────────────────────────────────────────────
# 2. TemporalSim
# ─────────────────────────────────────────────────────────────────────────────
TemporalSim <- function(nt, r_t, rho) {
  # Simule exactement un processus purement temporel multivarié de covariance
  #   C_ij(u) = beta_ij * exp(-r_ij |u|),   r_ij^2 = (r_ii^2 + r_jj^2) / 2,
  #   beta_ij = rho_ij * sqrt(r_ii r_jj) / r_ij   (exponentielle multivariée parcimonieuse)
  # rho : matrice de COVARIANCE p x p (semi-définie positive).
  # Construit la covariance complète (nt*p) x (nt*p) et en prend le Cholesky.
  # (L'ancienne version mélangeait p processus indépendants par chol(beta),
  #  ce qui donnait un mélange d'exponentielles et non exp(-r_ij |u|).)
  # Renvoie une matrice nt x p.
  p     <- length(r_t)
  rt_ij <- sqrt(0.5 * outer(r_t^2, r_t^2, '+'))
  beta  <- rho * sqrt(outer(r_t, r_t, '*')) / rt_ij
  U     <- abs(outer(seq_len(nt), seq_len(nt), '-'))
  K     <- matrix(0, nt * p, nt * p)
  for (i in seq_len(p)) for (j in seq_len(p)) {
    K[(i - 1) * nt + seq_len(nt), (j - 1) * nt + seq_len(nt)] <- beta[i, j] * exp(-rt_ij[i, j] * U)
  }
  Lk <- t(chol(K + diag(1e-10, nt * p)))
  matrix(Lk %*% stats::rnorm(nt * p), nrow = nt, ncol = p)
}

# ─────────────────────────────────────────────────────────────────────────────
# 3. plot_multivariate_st_covariances
# ─────────────────────────────────────────────────────────────────────────────
plot_multivariate_st_covariances <- function(vgm, names) {
  empty_plot  <- ggplot2::ggplot() + ggplot2::theme_void()
  plot_matrix <- matrix(list(empty_plot), nrow = length(names), ncol = length(names))
  has_est     <- "vgmsim_est" %in% names(vgm)
  
  for (i in seq_along(names)) {
    for (j in seq_len(i)) {
      variable1    <- names[i]; variable2 <- names[j]
      filtered_vgm <- subset(vgm,
                             (v1 == variable1 & v2 == variable2) | (v1 == variable2 & v2 == variable1))
      
      p <- ggplot2::ggplot(filtered_vgm, ggplot2::aes(x = dist, color = factor(lagtime))) +
        ggplot2::geom_line(ggplot2::aes(y = vgmsim_true), linetype = "dashed", linewidth = 0.6) +
        ggplot2::geom_point(ggplot2::aes(y = cov)) +
        ggplot2::labs(title = paste(variable1, "vs", variable2), x = "", y = "") +
        ggplot2::theme_minimal() +
        ggplot2::theme(plot.title = ggplot2::element_text(size = 8), legend.position = "none")
      if (has_est)
        p <- p + ggplot2::geom_line(ggplot2::aes(y = vgmsim_est), linetype = "solid", linewidth = 0.6)
      
      last_row <- length(names); mid_col <- round(length(names) / 2)
      if (i == last_row && j == mid_col)
        p <- p + ggplot2::labs(x = "Distance (degree)")
      if (i == mid_col && j == 1)
        p <- p + ggplot2::labs(y = "Covariance")
      plot_matrix[j, i] <- list(p)
    }
  }
  
  lt_vals <- c("vrais paramètres" = "dashed", "paramètres estimés" = "solid")
  if (!has_est) lt_vals <- lt_vals[1]
  legend_plot <- ggplot2::ggplot(filtered_vgm, ggplot2::aes(x = dist, color = factor(lagtime))) +
    ggplot2::geom_point(ggplot2::aes(y = cov, shape = "empirique")) +
    ggplot2::geom_line(ggplot2::aes(y = vgmsim_true, linetype = "vrais paramètres")) +
    { if (has_est) ggplot2::geom_line(ggplot2::aes(y = vgmsim_est, linetype = "paramètres estimés")) } +
    ggplot2::theme_minimal() +
    ggplot2::scale_color_discrete("Time lag (day)") +
    ggplot2::scale_shape_manual(NULL, values = c(empirique = 16)) +
    ggplot2::scale_linetype_manual("Gneiting", values = lt_vals, breaks = names(lt_vals)) +
    ggplot2::guides(linetype = ggplot2::guide_legend(override.aes = list(color = "black")))
  
  plot_matrix[length(names), 1] <- list(ggpubr::get_legend(legend_plot))
  patchwork::wrap_plots(plot_matrix)
}
# ─────────────────────────────────────────────────────────────────────────────
# 4. Gneiting
# ─────────────────────────────────────────────────────────────────────────────
Gneiting <- function(h, u, par, rho2ij) {
  if (!is.numeric(par)) par <- as.numeric(par)

  a      <- par[.a];    b     <- par[.b];   c    <- par[.c]
  d      <- par[.d];    e     <- par[.e]
  Ai     <- par[.Ai];   Aj    <- par[.Aj]
  aii    <- par[.aii];  ajj   <- par[.ajj]
  nuii   <- par[.nuii]; nujj  <- par[.nujj]
  rho1ij <- par[.rho1ij]
  r2ii   <- par[.r2ii]; r2jj  <- par[.r2jj]
  r1ii   <- par[.r1ii]; r1jj  <- par[.r1jj]

  nuij <- (nuii + nujj) / 2
  aij  <- sqrt((aii^2 + ajj^2) / 2)
  r1ij <- sqrt((r1ii^2 + r1jj^2) / 2)
  r2ij <- sqrt((r2ii^2 + r2jj^2) / 2)

  etaij <- ((a * abs(u))^(2*b) + 1)^c -
    (Ai * Aj * ((d * abs(u))^(2*e) + 1)^(-c))

  w1 <- sqrt(r1ii * r1jj) / r1ij
  w2 <- if (r2ij == 0) 1 else sqrt(r2ii * r2jj) / r2ij   # r2 = 0 : pas de facteur exp(-r2|u|)

  cross_factor <- ((aii^nuii * ajj^nujj) / aij^(2*nuij)) *
    (gamma(nuij) / (gamma(nuii)^(1/2) * gamma(nujj)^(1/2))) *
    sqrt((1 - Ai^2) * (1 - Aj^2))

  beta1ij <- rho1ij * w1
  beta2ij <- rho2ij * w2 * cross_factor

  Temp       <- exp(-r1ij * abs(u))
  SpatioTemp <- Matern(abs(h), r = sqrt(aij^2 / etaij), v = nuij) *
    exp(-r2ij * abs(u)) / etaij

  beta1ij * Temp + beta2ij * SpatioTemp
}

# ─────────────────────────────────────────────────────────────────────────────
# 5. empirical_st_cov_pair (v2) + summarise_runs
# ─────────────────────────────────────────────────────────────────────────────
# =============================================================================
# empirical_st_cov_pair  (version 2)
#
# Covariance croisée empirique  C_ij(h, u) = Cov( Z_i(s, t), Z_j(s', t + u) )
# pour une paire de variables, sur des sites quelconques (grille ou stations).
#
# Changements par rapport à la version d'origine :
#  1. center = "none" par défaut : Z est dans l'espace gaussien, de moyenne 0
#     connue. On ne soustrait plus la moyenne empirique de chaque classe, ce
#     qui biaisait toute la courbe vers le bas (portées longues, peu de jours).
#     center = "global" soustrait une seule moyenne par variable (données réelles).
#  2. h = 0 est une classe exacte (s = s'). Les autres classes sont contiguës,
#     sans chevauchement, de largeur `step` ; chaque paire est dans une seule classe.
#  3. On renvoie dist_mean (distance moyenne réelle des paires de la classe) :
#     c'est à cette distance qu'il faut évaluer la théorie, pas au centre.
#  4. symmetrize = TRUE : pour i != j, moyenne de Cov(Z_i(t), Z_j(t+u)) et
#     Cov(Z_j(t), Z_i(t+u)) (le modèle est symétrique) -> moins de variance.
#  5. Calcul par produit matriciel (plus d'expand.grid) : mémoire O(ns^2).
#  6. Plus de dépendance à une variable globale `tmax`.
#  7. On renvoie n_pairs pour savoir sur combien de paires repose chaque point.
#
# L'erreur standard ne se calcule PAS ici : les paires d'une même simulation
# sont très corrélées. Elle se calcule entre réalisations indépendantes
# (voir summarise_runs() plus bas).
# =============================================================================
empirical_st_cov_pair <- function(data_v1, data_v2, wt_id, dates, coordinates,
                                  lagstime = 0:3,
                                  nb_points_distance = 10,
                                  h_max = NULL,
                                  center = c("none", "global"),
                                  symmetrize = TRUE) {
  center <- match.arg(center)
  dst    <- round(as.matrix(stats::dist(coordinates)), 3)
  if (is.null(h_max)) h_max <- max(dst) / 2
  step   <- h_max / (nb_points_distance - 1)

  # classe de chaque paire de sites : 0 = même site, k = distance ~ k * step
  cls <- ifelse(dst == 0, 0L, pmax(1L, as.integer(round(dst / step))))
  cls[cls > nb_points_distance - 1] <- NA
  classes <- 0:(nb_points_distance - 1)
  masks   <- lapply(classes, function(k) !is.na(cls) & cls == k)
  np      <- vapply(masks, sum, numeric(1))
  d_mean  <- vapply(masks, function(m) if (any(m)) mean(dst[m]) else NA_real_, numeric(1))

  if (center == "global") {
    data_v1 <- data_v1 - mean(data_v1[wt_id, ], na.rm = TRUE)
    data_v2 <- data_v2 - mean(data_v2[wt_id, ], na.rm = TRUE)
  }

  Ti <- generate_temporal_index_pairs(wt_id, dates, tmax = max(lagstime))

  do.call(rbind, lapply(lagstime, function(u) {
    Ti_u <- Ti[Ti[, "u"] == u, , drop = FALSE]
    nT   <- nrow(Ti_u)
    cv   <- rep(NA_real_, length(classes))
    if (nT > 0) {
      M <- crossprod(data_v1[Ti_u[, "t1"], , drop = FALSE],
                     data_v2[Ti_u[, "t2"], , drop = FALSE])     # M[s1, s2] = sum_t
      if (symmetrize) {
        M2 <- crossprod(data_v2[Ti_u[, "t1"], , drop = FALSE],
                        data_v1[Ti_u[, "t2"], , drop = FALSE])
        M  <- (M + t(M2)) / 2
      }
      cv <- vapply(seq_along(classes), function(k)
        if (np[k] == 0) NA_real_ else sum(M[masks[[k]]]) / (nT * np[k]), numeric(1))
    }
    data.frame(lagtime = u, dist = classes * step, dist_mean = d_mean,
               n_pairs = nT * np, cov = cv)
  }))
}

# -----------------------------------------------------------------------------
# Résumé sur plusieurs réalisations indépendantes : moyenne, erreur standard
# et, si la théorie est fournie (colonne `theory`), le score z.
#   runs : data.frame empilant les sorties de empirical_st_cov_pair, avec une
#          colonne `run` et les colonnes v1, v2.
# -----------------------------------------------------------------------------
summarise_runs <- function(runs) {
  key <- c("v1", "v2", "lagtime", "dist", "dist_mean")
  key <- intersect(key, names(runs))
  out <- do.call(rbind, lapply(split(runs, runs[key], drop = TRUE), function(d) {
    r <- d[1, key, drop = FALSE]
    r$cov    <- mean(d$cov, na.rm = TRUE)
    r$se     <- stats::sd(d$cov, na.rm = TRUE) / sqrt(sum(!is.na(d$cov)))
    r$n_runs <- sum(!is.na(d$cov))
    if ("theory" %in% names(d)) {
      r$theory <- d$theory[1]
      r$z      <- (r$cov - r$theory) / r$se
    }
    r
  }))
  rownames(out) <- NULL
  out[do.call(order, out[key]), ]
}

# ─────────────────────────────────────────────────────────────────────────────
# 6. build_vgm_for_plot
# ─────────────────────────────────────────────────────────────────────────────
build_vgm_for_plot <- function(parm_mean, coordinates, lagstime = 0:tmax,
                               nb_points_distance = 10) {
  dst       <- round(spatial_distance_matrix(coordinates), 3)
  dist_grid <- sort(unique(dst[dst > 0]))
  dist_grid <- seq(0, max(dist_grid)/2, length.out = nb_points_distance)

  do.call(rbind, lapply(seq_len(nrow(parm_mean)), function(idx) {
    par_row <- parm_mean[idx, ]
    par_vec <- c(
      par_row$a, par_row$b, par_row$c, par_row$d, par_row$e,
      par_row$Ai, par_row$Aj,
      par_row$aii, par_row$ajj,
      par_row$nuii, par_row$nujj,
      par_row$rho1ij,
      par_row$r2ii, par_row$r2jj,
      par_row$r1ii, par_row$r1jj
    )
    do.call(rbind, lapply(lagstime, function(u) {
      data.frame(
        v1      = par_row$v1,
        v2      = par_row$v2,
        lagtime = u,
        dist    = dist_grid,
        cov     = NA_real_,
        vgmsim  = Gneiting(h = dist_grid, u = u,
                            par = par_vec, rho2ij = par_row$rho2ij)
      )
    }))
  }))
}

# ─────────────────────────────────────────────────────────────────────────────
# 7. plot_band_covariances
# ─────────────────────────────────────────────────────────────────────────────
plot_band_covariances <- function(bvgm, names) {
  empty_plot  <- ggplot2::ggplot() + ggplot2::theme_void()
  plot_matrix <- matrix(list(empty_plot), nrow = length(names), ncol = length(names))

  for (i in seq_along(names)) {
    for (j in seq_len(i)) {
      v1_ <- names[i]; v2_ <- names[j]
      df  <- subset(bvgm, (v1 == v1_ & v2 == v2_) | (v1 == v2_ & v2 == v1_))

      p <- ggplot2::ggplot(df, ggplot2::aes(x = dist, color = factor(lagtime),
                                            fill  = factor(lagtime))) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), alpha = 0.25, color = NA) +
        ggplot2::geom_line(ggplot2::aes(y = mid), linewidth = 0.7) +
        ggplot2::geom_line(ggplot2::aes(y = vgmsim), linetype = "dashed",
                           linewidth = 0.6, color = "black") +
        ggplot2::labs(title = paste(v1_, "vs", v2_), x = "", y = "") +
        ggplot2::theme_minimal() +
        ggplot2::theme(plot.title = ggplot2::element_text(size = 8),
                       legend.position = "none")

      last_row <- length(names); mid_col <- round(length(names) / 2)
      if (i == last_row && j == mid_col)
        p <- p + ggplot2::labs(x = "Distance (degree)") +
          ggplot2::theme(axis.text.x = ggplot2::element_text(),
                         axis.ticks.x = ggplot2::element_line())
      if (i == mid_col && j == 1)
        p <- p + ggplot2::labs(y = "Covariance") +
          ggplot2::theme(axis.text.y = ggplot2::element_text(),
                         axis.ticks.y = ggplot2::element_line())

      plot_matrix[j, i] <- list(p)
    }
  }

  legend_plot <- ggplot2::ggplot(subset(bvgm, v1 == names[1] & v2 == names[1]),
                                 ggplot2::aes(x = dist, color = factor(lagtime))) +
    ggplot2::geom_line(ggplot2::aes(y = mid)) +
    ggplot2::scale_color_discrete("Time lag (day)") +
    ggplot2::theme_minimal()

  plot_matrix[length(names), 1] <- list(ggpubr::get_legend(legend_plot))
  patchwork::wrap_plots(plot_matrix)
}
