.numeric_tolerance <- 1e-6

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
.rho1ij  <- 12  # correlation temporelle pure 
.r2ii    <- 13  # décroissance exp. spatiotemporelle variable i
.r2jj    <- 14  # décroissance exp. spatiotemporelle variable j
.r1ii    <- 15  # décroissance exp. temporelle variable i
.r1jj    <- 16
.rho2ij  <- 17
.rho1ii  <- 18  # only used for boundarires and init values

# ============================================================
# indices locaux de init_space_par
# ============================================================
.matern_a   <- 1   # portée Matérn dans loglik_spatial
.matern_nu  <- 2   # lissage Matérn dans loglik_spatial

# ============================================================
# Bornes sup et inf
# ============================================================

# Pour loglik_spatial
.lower_spatial <- c(
  1/12.80625,    # .matern_a  : portée > 0 (1/taille domaine)
  0.25     # .matern_nu : lissage >= 0.25 Viens de Denis a rechecker
)
.upper_spatial <- c(
  1/0.4,     # .matern_a  : pas de borne supérieure
  3        # .matern_nu : lissage <= 3
)
.lower <- c(
  .numeric_tolerance,    # a > 0
  .numeric_tolerance,    # 0 < b <= 1
  0,       # 0 <= c <= 1
  .numeric_tolerance,    # d > 0
  .numeric_tolerance,    # 0 < e <= 1
  0,       # 0 <= Ai < 1
  0,       # 0 <= Aj < 1
  1/12.80625,    # aii > 0 Temporaire ici spatial_coordinatesr
  1/12.80625,    # ajj > 0 Temporaire ici spatial_coordinates
  0.25,    # nuii >= 0.25 (Matérn valide)
  0.25,    # nujj >= 0.25
  -1,      # rho1ij >= -1 (cross-pair)
  .numeric_tolerance,    # r2ii > 0
  .numeric_tolerance,    # r2jj > 0
  .numeric_tolerance,    # r1ii > 0
  .numeric_tolerance,    # r1jj > 0
  -Inf,    # rho2ij
  0        # rho1ii self-pair rho1ii >= 0
)

.upper <- c(
  100,        # a
  1,          # b <= 1
  1,          # c <= 1
  100,        # d
  1,          # e <= 1
  1 - .numeric_tolerance,   # Ai < 1
  1 - .numeric_tolerance,   # Aj < 1
  1/0.4,        # aii (max = 1/taille pixel) Temporaire ici spatial_coordinates
  1/0.4,        # ajj Temporaire ici spatial_coordinates
  3,          # nuii <= 3 (suffisant physiquement)
  3,          # nujj <= 3
  1,        # rho1ij <= 1 (self et cross)
  5,        # r2ii < 5
  5,        # r2jj < 5
  5,        # r1ii < 5 
  5,        # r1jj < 5
  Inf,      # rho2ij
  1         # rho1ii self-pair rho1ii <= 1
)

# ============================================================
# Valeurs initiales
# ============================================================
.init_spatial <- c(
  1,       # .matern_a  : valeur initiale portée
  1      # .matern_nu : valeur initiale lissage
)

.init <- c(
  0.5,     # a = 1 
  0.5,   # b = 0.5 (milieu de (0,1])
  0.5,   # c = 0.5 (milieu de [0,1])
  0.5,     # d = 1 
  0.5,   # e = 0.5 (milieu de (0,1])
  0.1,   # Ai
  0.1,   # Aj
  1,     # aii (depuis par_s)
  1,     # ajj (depuis par_s)
  1,   # nuii (depuis par_s)
  1,   # nujj (depuis par_s)
  0.1, # rho1ij self-pair
  1,     # r2ii
  1,     # r2jj
  1,     # r1ii
  1,     # r1jj
  1,      #rho2ij
  0.5    # rho1ii
)

# Optimization method to use in optim
#.optim_method = "BFGS"
.optim_method = "L-BFGS-B"
#.optim_method = "CG"
#.optim_method = "SANN"


#' Check parameters validities
#' @param parameters_values a vector of parameters ordered as in parameters.R
#' @param parameters_id a vector of parameters to check
#' @description
#' Check specific parameters `parameters_id` in a vector of parameters values 
#' `parameters_values` ordered as in parameters.R indices.
#' @return TRUE if all parameters are in theirs boundatries, otherwise FALSE
check_parameters_validity <- function(parameters_values, parameters_id){

  # get variable name in parameters.R (ex: .a)
  parameters_name <- unique(paste0(".",sub("^[^:]*:", "", parameters_id)))

  # check each parameters is under boundaries
  validities <- sapply(parameters_name, function(p){
    param_id <- get(p)
    ## TODO check if rho1ij or rho1ii v1 == v2 un parameters_id lower limit is not the same
    return(.lower[param_id] - .numeric_tolerance <= parameters_values[param_id]
        && parameters_values[param_id] <= .upper[param_id] + .numeric_tolerance)
  })
  
  if(all(validities) == FALSE){
    print("Parameters boundaries unvalid")
    print(parameters_id)
    print(parameters_values)
    sapply(parameters_name, function(p){
    param_id <- get(p)
    sprintf("%s %.20f <= %.20f && %.20f <= %.20f",p, .lower[param_id],parameters_values[param_id], parameters_values[param_id], .upper[param_id])
    })
    #warning(paste("Parameters boundaries unvalid",paste(parameters_name, collapse = " ")))
    } 
    
  # return FALSE if any is FALSE
  #return(all(validities))
  warning("check_parameters_validity is disable (always return TRUE")
  return(TRUE)
}