#' @title Matern Covariance Function
#'
#' @description
#' Computes the Matérn covariance function for a vector of distances, with
#' range parameter \eqn{r} and smoothness parameter \eqn{\nu}. This is the
#' spatial kernel \eqn{C_\mathcal{M}} used inside the Gneiting space-time
#' covariance (\code{\link{Gneiting}}, \code{\link{full_spatio_temporal_cov}}).
#'
#' @details
#' This function implements the methods described in Sections 2.4 in Equation 9 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#' 
#' \deqn{
#'   C_\mathcal{M}(h; r, \nu) = \frac{2^{1-\nu}}{\Gamma(\nu)}
#'   \left(r h\right)^{\nu} K_{\nu}\!\left(r h\right),
#'   \qquad \nu > 0,\ r > 0,
#' }
#' 
#' where \eqn{K_{\nu}} is the modified Bessel function of the second kind and
#' \eqn{\Gamma} the gamma function. The model is valid in any spatial
#' dimension, normalised so that \eqn{C_\mathcal{M}(0; r, \nu) = 1}, and
#' corresponds to a correlation function.
#'
#' @param h Numeric vector of distances between points.
#' @param r Scalar range parameter of the Matern function, affecting the spatial correlation decay.
#' @param v Scalar smoothness parameter of the Matern function, controlling the smoothness of the resulting field.
#'
#' @return Numeric vector representing the covariance values calculated using the Matern function for the distances in `h`.
#'
#' #' @seealso \code{\link{Gneiting}}, \code{\link{full_spatio_temporal_cov}},
#'   \code{\link{compute_rho2}}
#' 
#' @md
#' @keywords internal
Matern <- function(h, r, v) {
  rt <- (2^(1 - v)) / gamma(v) * ((r * abs(h))^v) * besselK(r * abs(h), nu = v)
  rt[h == 0] <- 1 # Ensures that the covariance at distance 0 is 1.
  return(rt)
}

#' @title Full Spatio-Temporal Covariance
#'
#' @description
#' Full covariance of the latent Gaussian fields of variables \eqn{i} and
#' \eqn{j} at spatial lag \eqn{\mathbf{h}} and temporal lag \eqn{u}.
#' \deqn{
#'   C_{ij}(\mathbf{h},u) = C^{(1)}_{ij}(u) + C^{(2)}_{ij}(\mathbf{h},u).
#' }
#'
#' @details
#'  This function implements the methods described in Section 2.4 in Equations 6 of the article
#' __Stochastic Environmental Research and Risk Assessment, 2025__ (DOI: 10.1007/s00477-024-02897-8).
#' 
#' \deqn{
#'   C_{ij}(\mathbf{h},u) = C^{(1)}_{ij}(u) + C^{(2)}_{ij}(\mathbf{h},u).
#' }
#' ## Temporal component (Eq. 7)
#' \deqn{
#' C_{ij}^{(1)}(u) = \beta^{(1)}_{ij} \exp\left(-r^{(1)}_{ij}|u|\right)
#' }
#' with
#' \deqn{
#' 2\left(r^{(1)}_{ij}\right)^2 = \left(r_{ii}^{(1)}\right)^2 + \left(r_{jj}^{(1)}\right)^2}
#' and
#' \deqn{
#' \beta^{(1)}_{ij} = \rho^{(1)}_{ij} \left(r_{ii}^{(1)} r_{jj}^{(1)}\right)^{1/2} \left(r_{ij}^{(1)}\right)^{-1}
#' }
#' 
#' ## Spatio-Temporal component (Eq. 8)
#' \deqn{
#'   C_{ij}^{(2)}(\mathbf{h},u) =  \beta_{ij}^{(2)} \exp(-r^{(2)}_{ij}|u|)
#'   \frac{1}{(\eta_{ij}(u)+1)^{d/2}} C_\mathcal{M}\left(\mathbf{h};\sqrt{\frac{a_{ij}^2}{\eta_{ij}(u)+1}}, \nu_{ij}\right)
#' }
#' with
#' \deqn{
#'   2\left(r^{(2)}_{ij}\right)^2 = \left(r_{ii}^{(2)}\right)^2 + \left(r_{jj}^{(2)}\right)^2
#' }
#' and
#' \deqn{
#'   2a^2_{ij} = a_{ii}^2 + a_{jj}^2 \quad \hbox{et}\quad 2\nu_{ij} = \nu_{ii} + \nu_{jj}
#' }
#'and  
#' \deqn{
#'   \eta_{ij}(u) =  \left((a |u|)^{2b} + 1\right)^{c} - A_{i}A_{j} \left((d |u|)^{2e}+1\right)^{-c}
#' }
#' 
#' \deqn{
#'   \beta_{ij}^{(2)} = \rho^{(2)}_{ij} \frac{a_{ii}^{\nu_{ii}}a_{jj}^{\nu_{jj}}}{a_{ij}^{\nu_{ij}}} \frac{\Gamma(\nu_{ij})}{\Gamma({\nu_{ii}})^{1/2}\Gamma({\nu_{jj}})^{1/2}} \frac{\left( r_{ii}^{(2)}r_{jj}^{(2)}\right)^{1/2}}{r_{ij}^{(2)}} \sqrt{(1-{A_{i}}^2)(1-{A_{j}}^2)}
#' }
#' 
#' ## in the code
#' 
#' with d=2 in the code and \eqn{(\eta_{ij}(u)+1)^{d/2}} is coded as \eqn{\eta_{ij}(u)}
#' 
#' \eqn{w_{1,ij} = \sqrt{r^{(1)}_{ii} r^{(1)}_{jj}} / r^{(1)}_{ij}}
#' and \eqn{\rho^{(1)}_{ij}} read from `par[.rho1ij]`
#' 
#' \eqn{w_{2,ij} = \sqrt{r^{(2)}_{ii} r^{(2)}_{jj}} / r^{(2)}_{ij}}
#' 
#' @param h Numeric vector of spatial distances.
#' @param u Numeric vector of temporal lags.
#' @param par Numeric vector of pair parameters (see details, order `parameters.R`).
#' @param rho2ij Correlation \eqn{\rho^{(2)}_{ij}} between variables i and j.
#'
#' @return Numeric vector of covariance values \eqn{C_{ij}(\mathbf{h},u)}.
#'
#' @seealso \code{\link{Gneiting}}, \code{\link{Matern}}, \code{\link{compute_rho2}}, \code{\link{extract_rho1}}
#' 
#' @md
#' @keywords internal
full_spatio_temporal_cov <- function(h, u, par, rho2ij) {
    
  if (!is.numeric(par)) par <- as.numeric(par)
  
  # Unpack parameters from the 'par' vector for clarity.
  # a       <- par[.a]
  # b       <- par[.b]
  # c       <- par[.c]
  # d       <- par[.d]
  # e       <- par[.e]
  # Ai      <- par[.Ai]
  # Aj      <- par[.Aj]
  
  # aii     <- par[.aii]   # portée Matérn variable i
  # ajj     <- par[.ajj]   # portée Matérn variable j
  # nuii    <- par[.nuii]  # lissage Matérn variable i
  # nujj    <- par[.nujj]  # lissage Matérn variable j
  rho1ij  <- par[.rho1ij]  # correlation temporelle pure 
  r2ii    <- par[.r2ii]  # décroissance exp. spatiotemporelle variable i
  r2jj    <- par[.r2jj]  # décroissance exp. spatiotemporelle variable j
  r1ii    <- par[.r1ii]  # décroissance exp. temporelle variable i
  r1jj    <- par[.r1jj]
  
  # # Cross parameters (calculated, never stored)
  r1ij <- sqrt((r1ii^2 + r1jj^2) / 2)
  r2ij <- sqrt((r2ii^2 + r2jj^2) / 2)
  
  # Weights
  w1 <- ifelse(r1ij > 0, sqrt(r1ii * r1jj) / r1ij, 1)
  w2 <- ifelse(r2ij > 0, sqrt(r2ii * r2jj) / r2ij, 1)
  
  beta1ij <- rho1ij * w1
  beta2ij <- rho2ij * w2
   
  CC <- beta1ij * exp(-r1ij * abs(u)) + beta2ij * exp(-r2ij * abs(u)) * Gneiting(h, u, par)
  
  return(CC)
}

#' @title Gneiting's Spatio-Temporal Covariance Model
#'
#' @description
#' Computes the covariance based on Gneiting's spatio-temporal model.
#'
#' @details
#'  This function implements the methods described in Section 2.4 in Equations 8 of the article
#' *Stochastic Environmental Research and Risk Assessment, 2025* (DOI: 10.1007/s00477-024-02897-8).
#' 
#' From
#' \deqn{
#'   C_{ij}^{(2)}(\mathbf{h},u) =  \beta_{ij}^{(2)} \exp(-r^{(2)}_{ij}|u|)
#'   \frac{1}{(\eta_{ij}(u)+1)^{d/2}} C_\mathcal{M}\left(\mathbf{h};\sqrt{\frac{a_{ij}^2}{\eta_{ij}(u)+1}}, \nu_{ij}\right)
#' }
#' Gneiting : 
#' \deqn{
#'   \frac{1}{(\eta_{ij}(u)+1)^{d/2}} C_\mathcal{M}\left(\mathbf{h};\sqrt{\frac{a_{ij}^2}{\eta_{ij}(u)+1}}, \nu_{ij}\right)
#' }
#' 
#' Here :
#' \deqn{
#'   \frac{a_{ii}^{\nu_{ii}}a_{jj}^{\nu_{jj}}}{a_{ij}^{\nu_{ij}}} \frac{\Gamma(\nu_{ij})}{\Gamma({\nu_{ii}})^{1/2}\Gamma({\nu_{jj}})^{1/2}} \sqrt{(1-{A_{i}}^2)(1-{A_{j}}^2)}
#'   * \frac{1}{\eta_{ij}(u)} C_\mathcal{M}\left(\mathbf{h};\sqrt{\frac{a_{ij}^2}{\eta_{ij}(u)}}, \nu_{ij}\right)
#' }
#' 
#' and 
#' 
#' \deqn{
#'   \eta_{ij}(u) =  \left((a |u|)^{2b} + 1\right)^{c} - A_{i}A_{j} \left((d |u|)^{2e}+1\right)^{-c}
#' }
#' 
#'
#' @param h Numeric vector of spatial distances.
#' @param u Numeric vector of temporal distances.
#' @param par Numeric vector of all parameters for the covariance function (a, b, c, d, e, Ai, aii, nuii, ...).
#'
#' @return Numeric vector of covariance values calculated using Gneiting's model.
#'
#' @keywords internal
#' @md
Gneiting <- function(h, u, par) {
  
  if (!is.numeric(par)) par <- as.numeric(par)
  
  a       <- par[.a]
  b       <- par[.b]
  c       <- par[.c]
  d       <- par[.d]
  e       <- par[.e]
  Ai      <- par[.Ai]
  Aj      <- par[.Aj]
  aii     <- par[.aii]   # scale parameter Matérn variable i
  ajj     <- par[.ajj]   # scale parameter Matérn variable j
  nuii    <- par[.nuii]  # regularity Matérn variable i
  nujj    <- par[.nujj]  # regularity Matérn variable j
  
  nuij <- (nuii + nujj) / 2
  aij  <- sqrt((aii^2 + ajj^2) / 2)

  # speudo variogramme
  etaij <- ((a * abs(u))^(2*b) + 1)^c -
    (Ai * Aj * ((d * abs(u))^(2*e) + 1)^(-c))
  
  cross_factor <- ((aii^nuii * ajj^nujj) / aij^(2*nuij)) *
    (gamma(nuij) / (gamma(nuii)^(1/2) * gamma(nujj)^(1/2))) *
    sqrt((1 - Ai^2) * (1 - Aj^2))
  G <- cross_factor * Matern(abs(h), r = sqrt(aij^2 / etaij), v = nuij) / etaij
  return(G)
}

#' @title Construct Covariance Parameters DataFrame
#'
#' @description
#' Creates a data frame of covariance parameters for all possible pairs of variables. This function is
#' designed for internal use, facilitating the organization of parameters for spatio-temporal modeling.
#'
#' @details
#'  This function implements the methods described in Section 2.4 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' @param par Named vector of parameters.
#' @param names Character vector of variable names.
#'
#' @return A data frame where each row corresponds to a pair of variables (including self-pairs) filled with values specified in the 'par' vector.
#' and their associated spatio-temporal covariance parameters.
#'
#' @keywords internal
create_df_param <- function(par, names) {
  # Generate all possible pairs of variable names, including self-pairs, for parameter definitions
  ep <- generate_variable_index_pairs(names)
  pairs <- paste(ep[, 1], ep[, 2], sep = "-")
  # Initialize a data frame to be populated with parameter values
  J <- length(pairs)
  u <- data.frame(v1 = ep$v1, v2 = ep$v2, stringsAsFactors = FALSE)

  # For Parameters order see parameters.R to keep the right order
  # Assign common temporal parameters to all pairs
  u$a <- par["a"]
  u$b <- par["b"]
  u$c <- par["c"]
  u$d <- par["d"]
  u$e <- par["e"]
  
  # Loop through each pair to populate the data frame with corresponding parameter values
  for (i in seq_len(J)) {
    # Extract and assign specific parameters for each pair based on naming convention
    u$Ai[i] <- par[paste(u$v1[i], "Ai", sep = ":")]
    u$Aj[i] <- par[paste(u$v2[i], "Ai", sep = ":")]

    u$aii[i] <- par[paste(paste(u$v1[i], u$v1[i], sep = "-"), "aii", sep = ":")]
    u$ajj[i] <- par[paste(paste(u$v2[i], u$v2[i], sep = "-"), "aii", sep = ":")]

    u$nuii[i] <- par[paste(paste(u$v1[i], u$v1[i], sep = "-"), "nuii", sep = ":")]
    u$nujj[i] <- par[paste(paste(u$v2[i], u$v2[i], sep = "-"), "nuii", sep = ":")]

    u$rho1ij[i] <- par[paste(paste(u$v1[i], u$v2[i], sep = "-"), "rho1ij", sep = ":")]

    # r2ii, r2jj — spatio-temporal exponential decay (per variable)
    u$r2ii[i] <- par[paste(u$v1[i], "r2ii", sep = ":")]
    u$r2jj[i] <- par[paste(u$v2[i], "r2ii", sep = ":")]
    
    # r1ii, r1jj — purely temporal exponential decay (per variable)
    u$r1ii[i] <- par[paste(u$v1[i], "r1ii", sep = ":")]
    u$r1jj[i] <- par[paste(u$v2[i], "r1ii", sep = ":")]
    
    u$rho2ij[i] <- par[paste(paste(u$v1[i], u$v2[i], sep = "-"), "rho2ij", sep = ":")]
  }
  return(u)
}

#' @title Compute rho2 Correlations
#'
#' @description
#' This function calculates the beta correlation coefficients between variables based on the Gneiting function, adjusted for a correction term. It is intended for internal use within package functions to adjust initial correlation values using specified parameters.
#'
#' @details
#' This function implements the methods described in Section 2.4 in Equation 8 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' The matrix \eqn{[\rho^{(2)}_{ij}]_{i,j=1}^p} is estimated from all the other parameters.
#' Starting from the covariance parameterisation expressed at \eqn{\mathbf{h}=0} and \eqn{u=0},
#' we have
#' \deqn{
#'   C(0,0) = \rho^{(1)}_{ij} \left(r_{ii}^{(1)} r_{jj}^{(1)}\right)^{1/2} \left(r_{ij}^{(1)}\right)^{-1}
#'          + \rho^{(2)}_{ij} w_{2,ij}
#'          = \rho^{(1)}_{ij} w_{1,ij} + \rho^{(2)}_{ij} w_{2,ij},
#' }{C(0,0) = rho1_ij * w1_ij + rho2_ij * w2_ij}
#' where \eqn{w_{2,ij}} denotes the whole term multiplying \eqn{\rho^{(2)}_{ij}} in the 
#' space-time component of the covariance (Eq. 5). This yields
#' \deqn{
#'   \hat{\rho}^{(2)}_{ij} = \frac{C(0,0) - \rho^{(1)}_{ij} w_{1,ij}}{w_{2,ij}},
#' }{hat(rho2_ij) = (C(0,0) - rho1_ij * w1_ij) / w2_ij}
#' where \eqn{C(0,0)} is the pointwise correlation between the two variables at
#' \eqn{\mathbf{h}=0, u=0} (the latent field has unit variance, so correlation and
#' covariance coincide), called \code{cr} in the code. Now let \code{cc} =
#' \eqn{C(0,0 \,;\, \rho^{(2)}_{ij}=1)}. Then
#' \deqn{ \code{cc} = \rho^{(1)}_{ij} w_{1,ij} + w_{2,ij}, }
#' and therefore
#' \deqn{ w_{2,ij} = \code{cc} - \rho^{(1)}_{ij} w_{1,ij}. }
#' Consequently,
#' \deqn{
#'   \hat{\rho}^{(2)}_{ij} = \frac{\code{cr} - \rho^{(1)}_{ij} w_{1,ij}}
#'                                {\code{cc} - \rho^{(1)}_{ij} w_{1,ij}}.
#' }
#' Mathematically the matrix \eqn{[\hat{\rho}^{(2)}_{ij}]_{i,j=1}^p} is positive definite,
#' but once computed from the data and the estimated parameters this may need to be checked.
#' When it is not positive definite, it is made positive definite by \code{Matrix::nearPD}.
#'
#' @param parm A data frame or list containing parameters for the Gneiting function.
#' @param names A vector of variable names (e.g., "temperature", "wind") to calculate correlations between.
#' @param cr Matrix of initial correlation values between the variables.
#'
#' @return Symmetric matrix of adjusted correlation coefficients (rho2if) between the variables.
#' where each element [i, j] represents the correlation coefficient
#'  between variables i and j, adjusted based on the Gneiting function.
#'
#' @importFrom Matrix nearPD
#' @keywords internal
compute_rho2 <- function(parm, names, cr) {
  J <- length(names)
  rho2 <- matrix(0, ncol = J, nrow = J)
  colnames(rho2) <- rownames(rho2) <- names
  
    # ite on pair variables existing in names
  # Subset with drop = FALSE before comparing: `parm[which(parm$v1 == names)]`
  # indexes columns when `which()` returns a single row, so `$v2` came back
  # NULL in the univariate case and the loop silently never ran.
  self_pairs <- parm[parm$v1 %in% names, , drop = FALSE]
  for(pair_indice in which( self_pairs$v2 %in% names) ) {
    v1  <- parm[pair_indice, "v1"]
    v2  <- parm[pair_indice, "v2"]
    parameters_pair <- as.numeric(parm[pair_indice,-c(1,2)])

    # w1,ij = sqrt(r1ii * r1jj) / r1ij
    r1ij   <- sqrt((parameters_pair[.r1ii]^2 + parameters_pair[.r1jj]^2) / 2)
    w1     <- sqrt(parameters_pair[.r1ii] * parameters_pair[.r1jj]) / r1ij
    rho1ij <- parameters_pair[.rho1ij]
      
    cc    <- full_spatio_temporal_cov(0, 0, parameters_pair, rho2ij = 1)
      
    # denom = w2,ij = cc - rho1ij*w1
    denom <- cc - rho1ij * w1
      
    rho2ij <- (cr[v1, v2] - rho1ij * w1) / denom
    
    if (v1 == v2) {
      # La diagonale bornée entre 0 et 1. 
      rho2ij <- clamp(rho2ij, min=0, max=1)
    } else {
      # Hors diagonale [-1, 1] 
      rho2ij <- clamp(rho2ij, min=-1, max=1)
    }
    
    rho2[v1, v2] <- rho2[v2, v1] <- rho2ij
  }
  
  # Vérifier DP et corriger si nécessaire
  rho2 <- as.matrix(Matrix::nearPD(rho2)$mat)
  dimnames(rho2) <- list(names, names)

  return(rho2)
}

#' @title update rho2ij values in a names vector
#'
#' @description
#' extract values from rho2ij matrix for each variables pairs and save it in a named vector as 'variable1-variable2:rho2ij' index.
#'
#' @param par_all a named vector containing variables pairs rho2ij values and models values.
#' @param names character vector specifying the variable names for which rho2ij is in vector rho2ij and pair have to be updates.
#' @param rho2ij a square matrix containing rho2ij values indiced by pairs number
#'
#' @return a named vector with variables pair rho2ij vlaues updates and the other model values.
#'
#' @keywords internal
update_rho2_parameters <- function(par_all, names, rho2ij) {
  # Generate all possible pairs of variable names, including self-pairs, for parameter definitions
  pairs_ind <- generate_variable_index_pairs(names)

  for( pairs_it in seq_len(nrow(pairs_ind)) ) {
    v1 <- pairs_ind[pairs_it, 1]
    v2 <- pairs_ind[pairs_it, 2]
    
    if( !is.na(par_all[paste0(v1,"-",v2,":rho2ij")])) par_all[paste0(v1,"-",v2,":rho2ij")] <- rho2ij[v1,v2]
    else par_all[paste0(v2,"-",v1,":rho2ij")] <- rho2ij[v2,v1]
  }
  
  return(par_all)
  }

#' @title Extract Correction Terms Matrix
#'
#' @description
#' Extracts a matrix of correction terms ('rho1ij') for each pair of variables based on the model parameters provided in 'parm'. Designed for internal use to facilitate calculations involving correction terms in spatial or spatio-temporal modeling.
#'
#' @details
#' This function implements the methods described in Sections 2.4 in Equation 8 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' @param parm A data frame or list containing the model parameters, including 'rho1ij' values.
#' @param names Character vector specifying the variable names for which correction terms are to be calculated.
#'
#' @return A square matrix where each element [i, j] represents the correction term ('rho1ij') between the ith and jth variables, facilitating the adjustment of correlations or covariances between them.
#'
#' @keywords internal
extract_rho1 <- function(parm, names) {
  rho1 <- sapply(names, function(v1) {
    sapply(names, function(v2) {
      rho1ij <- parm$rho1ij[parm$v1 == v1 & parm$v2 == v2 | parm$v1 == v2 & parm$v2 == v1]
      return(rho1ij)
    })
  })
  rho1 <- matrix(rho1, nrow = length(names), ncol = length(names))  # ← forcer matrice (byrow=TRUE non necessaire matrice carré et symétrique)
  rownames(rho1) <- colnames(rho1) <- names
  return(rho1)
}

#' @title Total Log-Likelihood Calculation
#'
#' @description
#' Calculates the total log-likelihood for spatial or spatio-temporal data across all variable pairs.
#' Utilizes the Gneiting spatio-temporal covariance model to integrate log-likelihood contributions from each variable pair.
#' This function is core to the optimization process within model fitting.
#'
#' @details
#' This function implements the methods described in Section 3.3 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' @param par Vector of parameter estimates currently being optimized.
#' @param parms Indices or names of parameters within 'par' that are subject to update.
#' @param par_all Comprehensive list of all model parameters, including those not currently being optimized.
#' @param data 3D array of observed data across locations, times, and variables.
#' @param names Character vector of variable names.
#' @param Vi Matrix indicating all combinations of variables for analysis.
#' @param h Spatial distances vector for variable pairs.
#' @param u Temporal distances vector for variable pairs.
#' @param uh Combined matrix of spatial and temporal distances with additional identifiers.
#' @param ep Data frame defining variable pairs for analysis.
#' @param cr Initial correlation matrix across variables.
#  rho2: Precomputed rho2 cross-correlation matrix for all pairs.
#'
#' @return Negatif total log-likelihood value for the observed data given the current model parameters.
#'
#' @importFrom VGAM pbinorm
#' @importFrom parallel mclapply
#' @importFrom stats rnorm pnorm
#' @keywords internal
loglik <- function(par, parms, par_all, data, names, Vi, h, u, uh, cr) {
  
  MONITOR <- isTRUE(as.logical(Sys.getenv("MONITOR")))
  
  J <- length(names)
  pairs <- paste(Vi[, 1], Vi[, 2], sep = "-")
  par_all[parms] <- par
  
  parm <- create_df_param(par_all, names)
  parm <- create_df_param(update_rho1_parameters(par_all, names, extract_rho1(parm, names)), names)
  rho2 <- try(compute_rho2(parm, names, cr), silent = T)
  # A rechecker
  #be   <- try(chol(rho2), silent = TRUE)

  if (!is.character(rho2)) {

    parmm <- lapply(1:nrow(Vi), function(v) {
      as.numeric(parm[(parm$v1 == Vi[v, 1] & parm$v2 == Vi[v, 2]) |
                        (parm$v1 == Vi[v, 2] & parm$v2 == Vi[v, 1]), ][, -c(1, 2)])
    })
    u <- uh[, 1]
    h <- uh[, 2]

    ncores <- getCores()
    if (.Platform$OS.type == "windows") {
      ll <- lapply(1:nrow(Vi), function(v) {
        l1 <- l2 <- l3 <- l4 <- 0
        par <- parmm[[v]]
        if( FALSE && !check_parameters_validity(par, parms) ){
        # A rajouter les cas ou ca peut etre egale a 0 au detail genre nuii qui vaut 0.5. A rechecker le par feu sur rho1ij
        #if (any(par[c(.a:.nujj, .r2ii:.r1jj)] < 0) | any(par[c(.Ai:.Aj)] > 1) | abs(par[.rho1ij]) > 1+ 1e-9) {
          return(1e20)                                          # ← fini pour L-BFGS-B
        } else {
          cij <- full_spatio_temporal_cov(h = h, u = u, par = par, rho2ij = rho2[Vi[v, 1], Vi[v, 2]])
          cij   <- pmax(pmin(cij, 0.99), -0.99)     # ← borner cij
          delta <- pmax(1 - cij^2, 0.01)                     # ← éviter delta=0
          v1 <- data[, , Vi[v, 1]]
          v1 <- v1[cbind(uh[, 3], uh[, 5])]
          v2 <- data[, , Vi[v, 2]]
          v2 <- v2[cbind(uh[, 4], uh[, 6])]
          dz <- !(h == 0 & u == 0 & Vi[v, 1] == Vi[v, 2])
          cij   <- cij[dz]
          delta <- delta[dz]
          v1    <- v1[dz]
          v2    <- v2[dz]
          uh_dz <- uh[dz, ] 
          
          id1 <- (v1 == 0) & (!v2 == 0) & (Vi[v, 1] == "Precipitation") # Z(s1,t) ≤ T1 et Z(s2,t) > T2
          id2 <- (!v1 == 0) & (v2 == 0) & (Vi[v, 2] == "Precipitation") # Z(s1,t) > T1 et Z(s2,t) ≤ T2
          id4 <- (!v1 == 0) & (!v2 == 0)                                # Z(s1,t) > T1 et Z(s2,t) > T2
          id3 <- (v1 == 0) & (v2 == 0) & (Vi[v, 1] == "Precipitation") & (Vi[v, 2] == "Precipitation") # Z(s1,t) ≤ T1 et Z(s2,t) ≤ T2
          
          #threshold can't be -Inf (0.99 quantile -> -2.58)
          uh_dz[, 8][which(uh_dz[, 8] == -Inf)] <- -2.58
          uh_dz[, 7][which(uh_dz[, 7] == -Inf)] <- -2.58
          
          if (!length(which(id1 == TRUE)) == 0) {
            l1 <- sum(log(pnorm((uh_dz[id1, 7] - cij[id1] * v2[id1]) / sqrt(delta[id1]))), na.rm = TRUE)
          }
          if (!length(which(id2 == TRUE)) == 0) {
            l2 <- sum(log(pnorm((uh_dz[id2, 8] - cij[id2] * v1[id2]) / sqrt(delta[id2]))), na.rm = TRUE)
          }
          if (!length(which(id3 == TRUE)) == 0) {
            rho_bound <- pmin(pmax(cij[id3], -0.99999999), 0.99999999)
            #l3 <- sum(log(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = rho_bound)), na.rm = TRUE)
            l3 <- sum(log(pmax(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = rho_bound), 1e-15)), na.rm = TRUE)
          }
          if (!length(which(id4 == TRUE)) == 0) {
            l4 <- sum((-1 / 2) * (log(delta[id4]) + (v1[id4]^2 - (2 * cij[id4] * v1[id4] * v2[id4]) + v2[id4]^2) / delta[id4]), na.rm = TRUE)
          }
          
          result_pair <- l1 + l2 + l3 + l4
          if (!is.finite(result_pair)) return(1e20)            # ← protection finale paire
          return(result_pair)
        }
      })
    } else {
      ll <- parallel::mclapply(1:nrow(Vi), function(v) {
        l1 <- l2 <- l3 <- l4 <- 0
        par <- parmm[[v]]
        if( FALSE && !check_parameters_validity(par, parms) ){
        #if (any(par[c(.a:.nujj, .r2ii:.r1jj)] < 1e-6) | any(par[c(.Ai:.Aj)] > 1+ 1e-9) | abs(par[.rho1ij]) > 1 + 1e-9) {
          return(1e20)
        } else {
          cij <- full_spatio_temporal_cov(h = h, u = u, par = par, rho2ij = rho2[Vi[v, 1], Vi[v, 2]])
          cij   <- pmax(pmin(cij, 0.99), -0.99)     # ← borner cij
          delta <- pmax(1 - cij^2, 0.01)                     # ← éviter delta=0 double par feu
          v1 <- data[, , Vi[v, 1]]
          v1 <- v1[cbind(uh[, 3], uh[, 5])]
          v2 <- data[, , Vi[v, 2]]
          v2 <- v2[cbind(uh[, 4], uh[, 6])]
          dz <- !(h == 0 & u == 0 & Vi[v, 1] == Vi[v, 2])  #(même site) et (même temps) et (même variable) 
          cij   <- cij[dz]
          delta <- delta[dz]
          v1    <- v1[dz]
          v2    <- v2[dz]
          uh_dz <- uh[dz, ]  
          
          id1 <- (v1 == 0) & (!v2 == 0) & (Vi[v, 1] == "Precipitation") # Z(s1,t) ≤ T1 et Z(s2,t) > T2
          id2 <- (!v1 == 0) & (v2 == 0) & (Vi[v, 2] == "Precipitation") # Z(s1,t) > T1 et Z(s2,t) ≤ T2
          id4 <- (!v1 == 0) & (!v2 == 0)                                # Z(s1,t) > T1 et Z(s2,t) > T2
          id3 <- (v1 == 0) & (v2 == 0) & (Vi[v, 1] == "Precipitation") & (Vi[v, 2] == "Precipitation") # Z(s1,t) ≤ T1 et Z(s2,t) ≤ T2
          #Threshold can't be -Inf (0.99 quantile -> -2.58)
          uh_dz[, 8][which(uh_dz[, 8] == -Inf)] <- -2.58
          uh_dz[, 7][which(uh_dz[, 7] == -Inf)] <- -2.58
          
          if (!length(which(id1 == TRUE)) == 0) {
            l1 <- sum(pnorm((uh_dz[id1, 7] - cij[id1] * v2[id1]) / sqrt(delta[id1]),log.p = TRUE), na.rm = TRUE)
          }
          if (!length(which(id2 == TRUE)) == 0) {
            l2 <- sum(pnorm((uh_dz[id2, 8] - cij[id2] * v1[id2]) / sqrt(delta[id2]), log.p = TRUE), na.rm = TRUE)
          }
          if (!length(which(id3 == TRUE)) == 0) {
            rho_bound <- pmin(pmax(cij[id3], -0.99999999), 0.99999999)
            #l3 <- sum(log(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = rho_bound)), na.rm = TRUE)
            l3 <- sum(log(pmax(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = rho_bound), 1e-15)), na.rm = TRUE)
          }
          if (!length(which(id4 == TRUE)) == 0) {
            l4 <- sum((-1 / 2) * (log(delta[id4]) + (v1[id4]^2 - (2 * cij[id4] * v1[id4] * v2[id4]) + v2[id4]^2) / delta[id4]), na.rm = TRUE)
          }
          
          result_pair <- l1 + l2 + l3 + l4
          if (!is.finite(result_pair)) return(1e20)            # ← protection finale paire
          return(result_pair)
        }
      }, mc.cores = ncores, mc.set.seed = FALSE)
    }
     
    result <- -sum(unlist(ll))

    if (MONITOR) {write_loglik_monitoring(par, parms, names, result)}
    if (!is.finite(result) || result < 0 ) return(1e20)                       # ← protection finale globale
    return(result)
    
  } else {
    return(1e20)                                               # ← fini pour L-BFGS-B
  }
}

#' @title Log-Likelihood for Spatial Data
#'
#' @description
#' Calculates the log-likelihood for spatial data based on the Matérn covariance function. This function plays a pivotal role in estimating spatial parameters for geostatistical models in spatial models.
#'
#' @details
#' This function implements the methods described in Sections 2.4 and 3.3 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' @param par Vector containing parameters for the Matérn covariance function: range (`par[1]`) and smoothness (`par[2]`). Both parameters must be positive.
#' @param data data 3D array of observed spatial data.
#' @param h Vector of spatial distances between observations, used in the covariance function.
#' @param uh Matrix specifying indices for pairing spatial observations for which the log-likelihood is calculated.
#'        It must have at least 8 columns: the first 6 hold the lag, the distance and
#'        the two index pairs; columns 7 and 8 hold the truncation thresholds of the
#'        two paired observations, filled by `estimation_gf()` from `threshold_precip`.
#'        `-Inf` is accepted and replaced by the 0.99 quantile (-2.58); `NA` is an error.
#' @param v Index of the variable within `data` for which the log-likelihood is computed.
#'
#' @return negatif Log-likelihood value for the spatial data under the Matérn covariance model.
#'
#' @importFrom VGAM pbinorm
#' @importFrom stats rnorm pnorm
#' @keywords internal
loglik_spatial <- function(par, data, h, uh, v) {
  #debut <- Sys.time()

  # uh must carry the two threshold columns added by estimation_gf(). A NA
  # there (typically a caller indexing threshold_precip by the wrong key) would
  # otherwise only surface deep inside VGAM::pbinorm(), which refuses NAs with
  # a cryptic message. -Inf is a legitimate "always dry" threshold and is
  # replaced by the 0.99 quantile a bit further down.
  if (ncol(uh) < 8) {
    stop("loglik_spatial(): 'uh' must have at least 8 columns, the last two ",
         "holding the truncation thresholds of the two paired observations ",
         "(got ", ncol(uh), ").", call. = FALSE)
  }
  if (anyNA(uh[, 7:8])) {
    stop("loglik_spatial(): the threshold columns 7:8 of 'uh' contain ",
         sum(is.na(uh[, 7:8])), " NA(s). They must be filled per pair, as ",
         "estimation_gf() does with threshold_precip.", call. = FALSE)
  }

  # Penalize negative parameters to enforce model constraints.
  if (par[.matern_a]  < .lower_spatial[.matern_a] - .numeric_tolerance  |
      par[.matern_a] > .upper_spatial[.matern_a] + .numeric_tolerance |
      par[.matern_nu] < .lower_spatial[.matern_nu] - .numeric_tolerance |
      par[.matern_nu] > .upper_spatial[.matern_nu] + .numeric_tolerance ) {
    print("########## loglik_spatial boundaries")
    return(1e+20)
  } else {
    # Initialize components of the log-likelihood calculation.
    l1 <- l2 <- l3 <- l4 <- 0

    # Compute covariances using the Matérn function based on spatial distances 'h'.
    cij <- Matern(h, r = par[.matern_a] , v = par[.matern_nu])
    # cij peut valoir 1 et donc delta valoir 0 et donc log(0) = probleme et c'est atteint surtout quand h 
    # est nul ou tres petit 
    # sauf que le parfeu ensuite est fait avec la ligne dz <- !(h == 0). Mais il faut mettre un garde fou car 
    # h petit et arrondi on peut atteindre le cas 1 donc il faut un parfeu

    delta <- pmax(1 - cij^2, 1e-6)
    
    # Extract paired observations for variable 'v' based on spatial-temporal indices in 'uh'.
    v1 <- data[, , v]
    v1 <- v1[cbind(uh[, 3], uh[, 5])] # uh[,3] indice temps du premier élément t1,uh[,5]  indice site du premier élément s1
    v2 <- data[, , v]
    v2 <- v2[cbind(uh[, 4], uh[, 6])] # uh[,4] indice temps du deuxième élément t2, uh[,6] indice site du deuxième élément s2
    # mais comme on est a lag temporel nul on a toujours t1=t2
    # EXEMPLE ICI on a v1 ou v2 qui est → observation Z(site=68, temps=6) pour variable v. Car 
    
    # Exclude stationary points to focus on spatial variation.
    dz <- !(h == 0) #(même site)
    cij <- cij[dz]
    delta <- delta[dz]
    v1 <- v1[dz]
    v2 <- v2[dz]
    # On filtre uh sur dz aussi
    uh_dz <- uh[dz, ]
    
    # Identify scenarios based on zero and non-zero observations and compute respective components. 
    # Parfeu precipitation en plus car theoriquement v1 et v2 ne vaudront zero que pour la precipitation qui a threshold ou on atteint zero
    # On obtient jamais v1 ou v2 mais des nombres tres petits mais jamais zero en soit.
    id1 <- (v1 == 0) & (!v2 == 0) & (v == "Precipitation")# Z(s1,t) ≤ T  et Z(s2,t) > T
    id2 <- (!v1 == 0) & (v2 == 0) & (v == "Precipitation")# Z(s1,t) > T  et Z(s2,t) ≤ T
    id3 <- (v1 == 0) & (v2 == 0) & (v == "Precipitation") # Z(s1,t) ≤ T  et Z(s2,t) ≤ T
    id4 <- (!v1 == 0) & (!v2 == 0)  # Z(s1,t) > T  et Z(s2,t) > T
    # threshold
    uh_dz[, 8][which(uh_dz[, 8] == -Inf)] <- -2.58
    uh_dz[, 7][which(uh_dz[, 7] == -Inf)] <- -2.58

    # Aggregate log-likelihood components considering the identified scenarios.
    if (!length(which(id4 == T)) == 0) {
      l4 <- sum((-1 / 2) * (log(delta[id4]) + (v1[id4]^2 - (2 * cij[id4] * v1[id4] * v2[id4]) + v2[id4]^2) / delta[id4]))
    } 

    if (!length(which(id2 == T)) == 0) {
      l2 <- sum(pnorm((-cij[id2] * v1[id2]) / sqrt(delta[id2]),log.p = TRUE))
    } 
    
    if (!length(which(id1 == T)) == 0) {
      l1 <- sum(pnorm((-cij[id1] * v2[id1]) / sqrt(delta[id1]),log.p = TRUE))
    } 
    
    if (!length(which(id3 == T)) == 0) {
      rho_bound <- pmin(pmax(cij[id3], -0.99999999), 0.99999999)
      #l3 <- sum(log(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = cij[id3])))
      l3 <- sum(log(pmax(pbinorm(uh_dz[id3, 7], uh_dz[id3, 8], var1 = 1, var2 = 1, cov12 = rho_bound), 1e-15)), na.rm = TRUE)
    }


    #temps <- as.numeric(Sys.time() - debut, units = "secs")
    #print(paste0("Temp loglik ",temps))

    # Return the aggregated negative log-likelihood, adjusting for errors or infinite values.
    ll <- try(-(l1 + l2 + l3 + l4), silent = TRUE)
    if (is.character(ll) || is.infinite(ll)){
      ll <- 1e+20
      warning("# optimisation of loglik_spatial likelihood error : ll")
    }
    return(ll)
    }
}

#' @title Compute Empirical Spatial tail Covariances at time lag 0 for a pair of variable
#'
#' @description
#' Calculates spatial covariances for given spatio-temporal data pair of variables for sites distances greater than dist_threshold
#'
#' @details
#' \deqn{
#'   \widehat{Cov}_{[\forall {\bf s},{\bf s'}|d({\bf s},{\bf s'})>d_{max},\forall t \in X_k]}\left( Z_i({\bf s},t),Z_j({\bf s'},t)\right)
#' }
#' @param data 3D array representing time, location, and 2 variables dimensions of the spatio-temporal data.
#' @param wt_id Indices of weather types for which covariances are computed.
#' @param dist_matrix Precomputed distance matrix
#' @param dist_threshold distance threholds to start using data
#'
#' @return Data frame containing computed covariances for dist_threshold spatial distances and time lags 0.
#'
#' @importFrom stats cov
#' @keywords internal
spatial_tail_covariance <- function(data, wt_id, dist_matrix, dist_threshold) {
  # Validate input data structure
  if (length(dim(data)) < 3) {
    stop("data must be a 3D array.")
  }
  
  # pair id dates où lag == 0 et ids dans wt_id = k
  id_dates_at_lag0_wt <- cbind(wt_id, wt_id)
  # pair id coordinates avec distance d
  # reduce time using upper part of the matrix (estimation of cov)
  # and do not calcul cov two times s,s' and s',s
  #idx <- which(upper.tri(dist_matrix) & dist_matrix >= dist_threshold, arr.ind=TRUE)
  idx <- which(dist_matrix >= dist_threshold, arr.ind=TRUE)
  # toutes les dates du wt dans le lag 0 X coordinates pair id dans d
  d_x_c <- expand.grid(1:nrow(id_dates_at_lag0_wt), 1:nrow(idx))
  # toutes les pairs de dates X combinaisons de pair id coordinates possibles
  id_d <- id_dates_at_lag0_wt[d_x_c[, 1], ]
  # toutes les pair id de coordinates X combinaisons avec les pairs id dates
  id_x <- idx[d_x_c[, 2], ]
  x1 <- data[, , 1]
  x2 <- data[, , 2]
  # Compute covariance croisée
  # cov(Zi(s,t) , Zj(s', t))
  space_cov <- (cov(x1[cbind(id_d[, 1], id_x[, 1])], x2[cbind(id_d[, 2], id_x[, 2])]))
    
  return(data.frame(lagtime = 0, dist = dist_threshold, cov = space_cov))
}

#' @title Compute Spatio-Temporal Covariances
#'
#' @description
#' Calculates spatial and temporal covariances for given spatio-temporal data, facilitating the understanding of spatial and temporal variability in the context of different weather types.
#'
#' @details
#' This function implements the methods described in Section 2.4 of the article
#' \strong{Stochastic Environmental Research and Risk Assessment, 2025} (DOI: 10.1007/s00477-024-02897-8).
#'
#' @param data 3D array representing time, location, and variable dimensions of the spatio-temporal data.
#' @param wt_id Indices of weather types for which covariances are computed.
#' @param locations Matrix of spatial locations for the data points.
#' @param ds Precomputed distance matrix or NULL to compute distances from 'locations'.
#' @param dates Vector of dates corresponding to the time dimension of the data.
#' @param lagstime Vector of time lags for covariance computation.
#' @param dist Vector of spatial distances for covariance computation.
#' @param covgm Logical flag to compute cross-covariances (default TRUE).
#'
#' @return Data frame containing computed covariances for specified spatial distances and time lags, facilitating the analysis of spatial and temporal patterns in the data.
#'
#' @importFrom stats cov
#' @keywords internal
spacetime_cov <- function(data, wt_id, locations, ds = NULL, dates, lagstime = 0, dist, covgm = TRUE) {
  # Validate input data structure
  if (covgm && length(dim(data)) < 3) {
    stop("data must be a 3D array when 'covgm' flag is set.")
  }

  # Compute distance matrix if not provided
  if (is.null(ds)) {
    ds <- round(as.matrix(dist(locations)), 3)
  }

  # Compute covariance for zero distance to establish a baseline
  # Ici on calcul le dénominateur
  # maintenant wt_id <- toutes les dates de la saison et du wt
  # Pour le calcul de c1 et c2 on prendre u=0 et h=0 
  id <- cbind(wt_id, wt_id)
  idx <- which(ds == 0, arr.ind = TRUE)
  e <- expand.grid(1:nrow(id), 1:nrow(idx))
  # all times
  ide <- id[e[, 1], ]
  # all points
  idxe <- idx[e[, 2], ]

  ## Pourquoi x1 indice 2 et x2 indice 1 (cross qqch ?)
  if (covgm) {
    x1 <- data[, , 2]
    x2 <- data[, , 1]
  } else {
    x1 <- c(data[cbind(ide[, 1], idxe[, 1])])
    x2 <- c(data[cbind(ide[, 2], idxe[, 2])])
  }

  # Baseline covariances for normalization u=0 and h = 0
  c1 <- cov(x1[cbind(ide[, 1], idxe[, 1])], x1[cbind(ide[, 2], idxe[, 2])])
  c2 <- cov(x2[cbind(ide[, 1], idxe[, 1])], x2[cbind(ide[, 2], idxe[, 2])])

  ## la matrice est symétrique mais pour prendre les +u on devrait enlever le abs
  matrice_lag <- outer(dates, dates, function(d1,d2){
    #abs(as.numeric(d2 - d1))
    as.numeric(d2 - d1)
  })

  space_corr <- lapply(lagstime, function(u){
    # ids dates où lag == u
    id_dates_at_lag <- which( matrice_lag == u, arr.ind = TRUE)
    # pair id dates où lag == u et ids dans wt_id = k
    id_dates_at_lag_wt <- id_dates_at_lag[which(id_dates_at_lag[,1] %in% wt_id & id_dates_at_lag[,2] %in% wt_id),]

    # sur chaque distance évalué (ne doit pas prendre toutes les distance possibles ?)
    cv <- sapply(1:length(dist), function(i) {
      d <- dist[i]
      # pair id coordinates avec distance d
      #idx <- which(ds > d - 1 & ds < d + 1, arr.ind = TRUE)
      idx <- which(ds > d - 1, arr.ind = TRUE)
      # toutes les dates du wt dans le lag u X coordinates pair id dans d
      d_x_c <- expand.grid(1:nrow(id_dates_at_lag_wt), 1:nrow(idx))
      # toutes les pairs de dates X combinaisons de pair id coordinates possibles
      id_d <- id_dates_at_lag_wt[d_x_c[, 1], ]
      # toutes les pair id de coordinates X combinaisons avec les pairs id dates
      id_x <- idx[d_x_c[, 2], ]

      if (covgm) {
        x1 <- data[, , 2]
        x2 <- data[, , 1]
      } else {
        x1 <- c(data[cbind(id_d[, 1], id_x[, 1])])
        x2 <- c(data[cbind(id_d[, 2], id_x[, 2])])
      }

      # Compute covariance croisée (entre deux variables) et normalisation par les variance marginales
      # on obtient la corrélation croisée empirique
      # cov(Zi(s,t) , Zj(s, t+d))
      #return(cov(x1[cbind(id_d[, 1], id_x[, 1])], x2[cbind(id_d[, 2], id_x[, 2])]) / sqrt(c1 * c2))
      return(cov(x1[cbind(id_d[, 1], id_x[, 1])], x2[cbind(id_d[, 2], id_x[, 2])]))
    })
    return(data.frame(lagtime = u, dist = dist, cov = cv))
  })

  # Combine and return results
  return(do.call(rbind, space_corr))
}

#' @title Generate Covariance Matrices for Spatio-Temporal Model
#'
#' @description
#' Creates covariance matrices for each time lag and pair of variables using Gneiting's function, based on provided model parameters and spatial locations. These matrices are essential for multivariate space-time modeling, reflecting the covariance structure across space and time.
#'
#' @param par Parameters for the Gneiting covariance function, including details for variable pairs.
#' @param coordinates Matrix or data frame containing spatial coordinates for each location.
#' @param names Vector of variable names involved in the covariance calculations.
#' @param M Maximum time lag considered in the model.
#'
#' @return A list of covariance matrices for each time lag up to M, and for each pair of variables, where each matrix represents the spatial covariance structure for a given time lag and variable pair.
#'
#' @keywords internal
cov_matrices <- function(par, coordinates, names, M) {
  Nt <- M + 1 # Number of time points considered
  Ns <- nrow(coordinates) # Number of spatial locations
  Nv <- length(names) # Number of variables

  # Generate all combinations of time points and spatial locations
  d <- expand.grid(t1 = 1:Nt, t2 = 1:Nt, s1 = 1:Ns, s2 = 1:Ns)

  # Calculate time lags (u) and spatial distances (h) between all pairs of points
  u <- d$t1 - d$t2
  h <- ds(d$s1, d$s2, coordinates) # Calculate distances based on coordinates

  # Initialize a list to store covariance matrices
  cp <- lapply(1:Nt, function(t1) {
    cp_v1 <- lapply(names, function(v1) {
      cp_v2 <- lapply(names, function(v2) {
        # Retrieve parameters for the current pair of variables and calculate covariance
        cov_params <- par[(par$v1 == v1 & par$v2 == v2) | (par$v2 == v1 & par$v1 == v2), -c(1, 2)]
        rho2ij <- par$rho2ij[(par$v1 == v1 & par$v2 == v2) | (par$v2 == v1 & par$v1 == v2)]
        cov <- full_spatio_temporal_cov(h, u, cov_params, rho2ij)

        # Filter to the current time point and reshape the covariance values into a matrix
        up <- (d$t1 == t1) & (d$t2 == 1)
        dd <- d[up, ]
        co <- cov[up]
        cv <- matrix(0, ncol = Ns, nrow = Ns)
        for (i in 1:nrow(dd)) {
          cv[dd$s1[i], dd$s2[i]] <- co[i]
        }
        return(cv)
      })
      return(do.call(rbind, cp_v2))
    })
    return(do.call(cbind, cp_v1))
  })
  return(cp)
}
