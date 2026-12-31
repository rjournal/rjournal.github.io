rm(list=ls())

# install WMAP package
if (!requireNamespace("WMAP", quietly = TRUE)) {
  install.packages("WMAP")
}

# install.packages("WMAP_1.3.2.tar.gz", repos = NULL, type = "source")

library(WMAP)

###################################################################################
################ Section 3: Meta-analysis of breast cancer studies ################
data(demo)

###### Stage 1 analysis: balancing.weights()
set.seed(1)
num.random=25
output1 = balancing.weights(S, Z, X, method="FLEXOR", naturalGroupProp, num.random)

###### Stage 2 analysis: causal.estimate() 
## NOTE: Please run following codes together to get reproducible results!
######### FLEXOR results
set.seed(1)
num.random=25
B=200
output2.f = causal.estimate(S, Z, X, Y, B, method="FLEXOR", naturalGroupProp=naturalGroupProp, parallel = TRUE, num.random)

# 95% confidence intervals for the mean differences of the eight genes
CI.f = round(t(apply(output2.f$collatedOtherFeatures.mt, 1,
                     function(x) quantile(x,probs = c(0.025,0.975)))),2)

# 95% confidence intervals of the mean, median, and standard deviation
f.moments.ci = apply(output2.f$collatedMoments.ar, c(1, 2, 3), function(x) {
  quantile(x, probs = c(0.025,0.975))
})

## output results including point estimates and CIs separately for each comparison group:
write_res = function(estimates, CI){
  lower_bound <- CI[, 1]  # 2.5% confidence bound
  upper_bound <- CI[, 2]  # 97.5% confidence bound
  
  sapply(1:length(estimates), function(i) {
    paste0(round(estimates[i],2), " (", round(lower_bound[i], 2), ",", round(upper_bound[i], 2), ")")
  })
}

f.moments = list()
for(i in 1:8){
  f.moments[[i]] = cbind(group1 = write_res(output2.f$moments.ar[,1,i],
                                            t(f.moments.ci[,,1,i])), # group 1 mean sd median
                         group2 = write_res(output2.f$moments.ar[,2,i],
                                            t(f.moments.ci[,,2,i]))) # group 2 mean sd median
}


######### IGO and IC results
output2.igo = causal.estimate(S, Z, X, Y, B, method="IGO", parallel = TRUE, num.random)
output2.ic = causal.estimate(S, Z, X, Y, B, method="IC", parallel = TRUE, num.random)

####################################################
####### Reproduce Table V results #######
reproduce_table_V <- function(output2.f, output2.ic, output2.igo, B) {
  
  # Helper: write moments and 95% CI for each group
  write_CI_res <- function(output) {
    moments.ci <- apply(output$collatedMoments.ar, c(1, 2, 3), function(x) {
      quantile(x, probs = c(0.025, 0.975))
    })
    moments <- list()
    for (i in 1:8) {
      moments[[i]] <- cbind(
        group1 = write_res(output$moments.ar[, 1, i], t(moments.ci[, , 1, i])),
        group2 = write_res(output$moments.ar[, 2, i], t(moments.ci[, , 2, i]))
      )
    }
    return(moments)
  }
  
  # Helper: write sigma ratio sigma^(1) / sigma^(2) and its 95% CI
  write_sigma_ratio <- function(output) {
    sigma_ratio_est <- sapply(1:8, function(i)
      output$moments.ar[, , i][2, 1] / output$moments.ar[, , i][2, 2]
    )
    CI_sigma_ratio <- t(sapply(1:8, function(i) {
      sigma_ratio <- sapply(1:B, function(b)
        output$collatedMoments.ar[, , i, b][2, 1] / output$collatedMoments.ar[, , i, b][2, 2]
      )
      quantile(sigma_ratio, probs = c(0.025, 0.975))
    }))
    write_res(sigma_ratio_est, CI_sigma_ratio)
  }
  
  # Compute CIs for other features
  compute_CI <- function(output) {
    round(t(apply(output$collatedOtherFeatures.mt, 1,
                  function(x) quantile(x, probs = c(0.025, 0.975)))), 2)
  }
  CI.f   <- compute_CI(output2.f)
  CI.ic  <- compute_CI(output2.ic)
  CI.igo <- compute_CI(output2.igo)
  
  # Assemble Table V
  TableV_result <- lapply(1:3, function(i) {
    res_df <- cbind(
      flexor = as.vector(t(write_CI_res(output2.f)[[i]])),
      ic     = as.vector(t(write_CI_res(output2.ic)[[i]])),
      igo    = as.vector(t(write_CI_res(output2.igo)[[i]]))
    )
    res_df <- rbind(
      res_df,
      c(sprintf("%.2f (%.2f, %.2f)", output2.f$otherFeatures.v[i],   CI.f[i, 1],   CI.f[i, 2]),
        sprintf("%.2f (%.2f, %.2f)", output2.ic$otherFeatures.v[i],  CI.ic[i, 1],  CI.ic[i, 2]),
        sprintf("%.2f (%.2f, %.2f)", output2.igo$otherFeatures.v[i], CI.igo[i, 1], CI.igo[i, 2])),
      cbind(write_sigma_ratio(output2.f),
            write_sigma_ratio(output2.ic),
            write_sigma_ratio(output2.igo))[i, ]
    )
    rownames(res_df) <- c("lambda(1)", "lambda(2)", "sigma(1)", "sigma(2)",
                          "M(1)", "M(2)", "lambda(1) - lambda(2)", "sigma(1)/sigma(2)")
    res_df
  })
  
  names(TableV_result) <- c("COL9A3", "CXCL12", "IGF1")
  return(TableV_result)
}

# Run:
TableV_result <- reproduce_table_V(output2.f, output2.ic, output2.igo, B)
TableV_result

#####################################################################
################ Section 4: Simulation ##################
###### NOTE: In this Section, you may SKIP part 1 and 2, use the intermediate output .RData files (Rdata_scale_1) to save huge computation time, and proceed directly to Part 3. 

###### Part 1: genData.R: Simulation Data Generation Functions ####### 
genData <- function(X, N.tilde, betaMin, betaMax, overlapScaleInput, K = 2, J = 7, N0 = 1e6, Q = 12, cutoff = 0.9) {
  
  # Helper: Superpopulation Generation
  fn.SuperPop_MPS <- function(data, X, betaMin, betaMax, overlapScaleInput, N0, Q, cutoff) {
    # Initialize storage
    true_parm <- list()
    true_parm$betaMin <- betaMin
    true_parm$betaMax <- betaMax
    
    N0 <- N0  # Superpopulation size
    Q <- Q  # Number of clusters
    tmp <- kmeans(X, centers = Q)
    clusterProbs <- MCMCpack::rdirichlet(n = 1, alpha = rep(1, Q))
    c.v <- sample(1:Q, size = N0, replace = TRUE, prob = clusterProbs)
    
    # Create large synthetic population from X clusters
    X0 <- matrix(NA, nrow = N0, ncol = ncol(X))
    for (qq in 1:Q) {
      indx.qq <- which(c.v == qq)
      which.qq <- sample(tmp$size[qq], replace = TRUE, size = length(indx.qq))
      if (length(indx.qq) > 0) {
        X.qq <- X[tmp$cluster == qq, , drop = FALSE]
        X0[indx.qq, ] <- X.qq[which.qq, ]
      }
    }
    
    # Generate true group proportions (beta_z)
    alpha <- 1
    beta_z <- numeric(data$K)
    for (z in 1:(data$K - 1)) {
      u <- runif(1, betaMin, betaMax)
      beta_z[z] <- qbeta(u, 1, alpha)
    }
    beta_z[data$K] <- 1 - sum(beta_z[1:(data$K - 1)])
    
    # Compute overlap scale
    roSums.v <- rowSums(X0)
    overlapScale <- overlapScaleInput / mean(roSums.v)
    
    # Solve for omega_0 to match desired group proportion
    fn.tmp <- function(omega_0) {
      v <- exp(omega_0 + overlapScale * roSums.v)
      abs(mean(v / (1 + v)) - beta_z[2])
    }
    logit <- function(p) log(p / (1 - p))
    range_omega0 <- c(
      logit(beta_z[2]) + overlapScale * -max(roSums.v),
      logit(beta_z[2]) + overlapScale * -min(roSums.v)
    )
    tmp2 <- optimize(fn.tmp, interval = range_omega0)
    
    # Final omega vector
    true_parm$omega.v <- c(tmp2$minimum, rep(overlapScale, ncol(X)))
    v <- exp(true_parm$omega.v[1] + roSums.v * overlapScale)
    e_z2.v <- v / (1 + v)
    
    # Sample Z from Bernoulli(e_z2)
    Z.v <- rbinom(N0, 1, prob = e_z2.v) + 1
    
    # Determine differentially distributed covariates
    diff.v <- numeric(ncol(X))
    z1 <- Z.v == 1
    X1 <- X0[z1, ]
    X2 <- X0[!z1, ]
    cutoff <- cutoff
    
    for (tt in 1:ncol(X)) {
      if (length(unique(X[, tt])) == 2) {
        # Binary covariates
        p1 <- mean(X1[, tt])
        p2 <- mean(X2[, tt])
        p0 <- mean(c(X1[, tt], X2[, tt]))
        lik_alt <- sum(dbinom(X1[, tt], 1, p1, log = TRUE)) +
          sum(dbinom(X2[, tt], 1, p2, log = TRUE))
        lik_null <- sum(dbinom(X1[, tt], 1, p0, log = TRUE)) +
          sum(dbinom(X2[, tt], 1, p0, log = TRUE))
      } else {
        # Continuous covariates
        mu1 <- mean(X1[, tt])
        mu2 <- mean(X2[, tt])
        sd1 <- sd(X1[, tt])
        sd2 <- sd(X2[, tt])
        mu0 <- mean(c(X1[, tt], X2[, tt]))
        sd0 <- sd(c(X1[, tt], X2[, tt]))
        lik_alt <- sum(dnorm(X1[, tt], mu1, sd1, log = TRUE)) +
          sum(dnorm(X2[, tt], mu2, sd2, log = TRUE))
        lik_null <- sum(dnorm(X1[, tt], mu0, sd0, log = TRUE)) +
          sum(dnorm(X2[, tt], mu0, sd0, log = TRUE))
      }
      # Bayes factor-style rule
      diff.v[tt] <- plogis(lik_alt - lik_null) > cutoff #exp(lik_alt) / (exp(lik_alt) + exp(lik_null)) 
    }
    
    # Save summary info
    true_parm$superPop <- list(
      Q = Q,
      clusterProbs = as.vector(clusterProbs),
      beta_z = as.vector(beta_z),
      propCovariatesDifferent = mean(diff.v)
    )
    
    return(true_parm)
  }
  
  # Helper: Generate counterfactual and observed outcomes for each subject
  fn.genY <- function(targetRSq, data, true_parm) {
    # Compute the linear predictor (eta) matrix for each group
    # For simplicity, eta is initially the row sums of covariates (X)
    true_parm$eta.mt <- array(rowSums(data$flat$X), c(data$N, data$K))
    
    # Scale eta differently for each group
    true_parm$eta.mt <- t(t(true_parm$eta.mt) * 1:data$K)
    
    # Add an intercept (location shift) to make values positive
    true_parm$eta.mt <- true_parm$eta.mt + 50
    
    # Initialize eta vector to store values for assigned group
    true_parm$eta <- numeric(data$N)
    
    # Assign the eta value corresponding to the assigned treatment group
    for (zz in 1:data$K) {
      true_parm$eta[data$flat$Z == zz] <- true_parm$eta.mt[data$flat$Z == zz, zz]
    }
    
    # Compute residual standard deviation to achieve target R^2
    true_parm$sd.Y <- sd(true_parm$eta) * sqrt(1 / targetRSq - 1)
    
    # Generate counterfactual outcome matrix with added noise
    true_parm$Y_counterfact.mt <- true_parm$eta.mt + 
      array(rnorm(n = data$N * data$K, sd = true_parm$sd.Y), c(data$N, data$K))
    
    # Create observed outcome vector based on group assignment
    Y.vec <- numeric(data$N)
    for (zz in 1:data$K) {
      Y.vec[data$flat$Z == zz] <- true_parm$Y_counterfact.mt[data$flat$Z == zz, zz]
    }
    
    # Store observed outcome as a matrix (N rows × 1 column)
    data$flat$Y <- matrix(Y.vec, ncol = 1)
    
    # Store second moments (E[Y^2]) for later use
    true_parm$etaSq.mt <- true_parm$eta.mt^2 + true_parm$sd.Y^2
    
    # Return updated data and true parameters
    list(data, true_parm)
  }
  
  # Helper: Utility for folding study data
  foldData <- function(data) {
    foldObj <- function(obj, data) {
      obj2 <- if (!is.matrix(obj)) matrix(obj, ncol = 1) else obj
      folded <- vector("list", data$J)
      tmp.N.s <- c(0, cumsum(data$N.s))
      for (s in 1:data$J) {
        indx <- (tmp.N.s[s] + 1):tmp.N.s[s + 1]
        folded[[s]] <- matrix(obj2[indx, ], nrow = data$N.s[s])
      }
      if (!is.matrix(obj)) folded <- lapply(folded, as.vector)
      return(folded)
    }
    
    data$S <- foldObj(data$flat$S, data)
    data$X <- foldObj(data$flat$X, data)
    data$Y <- foldObj(data$flat$Y, data)
    data$Z <- foldObj(data$flat$Z, data)
    return(data)
  }
  
  # Helper: Sampling helper
  fn2.sample <- function(e.v) {
    sample(1:length(e.v), size = 1, prob = e.v)
  }
  
  
  data <- list()
  data$K <- K
  data$J <- J
  data$p <- ncol(X)
  data$which.binary <- which(sapply(apply(X, 2, unique), length) == 2)
  data$N <- N.tilde
  data$flat <- list()
  
  # Sample N.tilde rows from X
  indx <- sample(1:nrow(X), size = N.tilde, replace = TRUE)
  data$flat$X <- X[indx, ]
  
  # Generate superpopulation
  true_parm <- fn.SuperPop_MPS(data, X, betaMin, betaMax, overlapScaleInput, N0, Q, cutoff)
  
  # Compute P(Z=z|X)
  v = exp(true_parm$omega.v[1] + as.vector(data$flat$X %*% true_parm$omega.v[-1]))
  true_parm$e$z = matrix(NA, nrow = data$N, ncol = data$K)
  true_parm$e$z[, 2] = v / (1 + v)
  true_parm$e$z[, 1] = 1 - true_parm$e$z[, 2]
  
  # Initialize loop to ensure no (S,Z) strata is empty
  okayFlag <- FALSE
  attempt <- 1
  maxAttempts <- 500
  
  while (!okayFlag && attempt <= maxAttempts) {
    data$flat$Z <- factor(apply(true_parm$e$z, 1, fn2.sample), levels = 1:2)
    data$flat$S <- numeric(data$N)
    true_parm$E.ar <- array(NA, dim = c(data$N, data$K, data$J))
    
    for (zz in 1:data$K) {
      indx.zz <- data$flat$Z == zz
      roSums.v <- rowSums(data$flat$X)
      omega_z.v <- seq_len(data$J) * overlapScaleInput / mean(roSums.v)
      v.mt <- outer(roSums.v, omega_z.v, "*")
      prob <- exp(v.mt)
      prob <- sweep(prob, 1, rowSums(prob), "/")
      true_parm$E.ar[, zz, ] <- true_parm$e$z[, zz] * prob
      
      for (i in which(indx.zz)) {
        data$flat$S[i] <- which(rmultinom(1, 1, prob[i, ]) == 1)
      }
    }
    
    # Check if all strata (S,Z) are populated
    data$flat$S <- factor(data$flat$S, levels = 1:data$J)
    data$flat$Z <- factor(data$flat$Z, levels = 1:data$K)
    data$N.sz <- table(data$flat$S, data$flat$Z)
    data$N.s <- as.vector(table(data$flat$S))
    okayFlag <- all(data$N.sz > 0)
    attempt <- attempt + 1
  }
  
  if (!okayFlag) stop(paste("Failed to generate non-empty strata after", maxAttempts, "attempts"))
  
  # Generate outcome Y
  out <- fn.genY(targetRSq = 0.9, data, true_parm)
  data <- out[[1]]
  true_parm <- out[[2]]
  
  # Fold data by study
  data <- foldData(data)
  return(list(true_parm, data, attempt))
}

###### Part 2: run_all_sequential.R: runs all 250 simulation replicates using the WMAP package, saving outputs in a structured directory.  ####### 
###### NOTE: You may SKIP this part and proceed directly to the Part 3, and use the intermediate output .RData files (Rdata_scale_1) to save runtime 
run_simulation <- function(
    X,
    overlapScaleInput = 1,
    betaMax        = 1 - 1e-1,
    betaMin        = 1e-1,
    N.tilde        = 500,
    num.random     = 25,
    B              = 200,
    indep.reps     = 250,
    outcome_model = FALSE,
    target.dir     = NULL
) {
  
  `%<-%` <- zeallot::`%<-%`   # import zeallot pipe operator
  
  if (!requireNamespace("MCMCpack", quietly = TRUE)) {
    stop("Package 'MCMCpack' is required but not installed. Please run: install.packages('MCMCpack')")
  }
  
  # Set output directory
  if (is.null(target.dir)) {
    target.dir <- paste0("Rdata_scale_", gsub("\\.", "", as.character(overlapScaleInput)))
  }
  if (!dir.exists(target.dir)) dir.create(target.dir)
  
  # Helper: estimate using a specific method
  estimate_method <- function(method_name, ...) {
    tryCatch({
      WMAP::causal.estimate(method = method_name, ...)
    }, error = function(e) {
      cat("ERROR in", method_name, "estimate:\n")
      cat("Message:", e$message, "\n")
      NULL
    })
  }
  
  # Loop over replicates
  for (tt in 1:indep.reps) {
    cat("******************************\n")
    cat("** Started tt =", tt, "scale =", overlapScaleInput, "**\n")
    cat("******************************\n")
    
    set.seed(1000 + tt)
    
    tryCatch({
      c(true_parm, data, attempt) %<-% genData(
        X, N.tilde,
        overlapScaleInput = overlapScaleInput,
        betaMin = betaMin,
        betaMax = betaMax
      )
      
      common_args <- list(
        S = data$flat$S, Z = data$flat$Z,
        X = data$flat$X, Y = data$flat$Y,
        B = B, num.random = num.random,
        outcome_model = outcome_model, parallel = TRUE
      )
      
      output2.f   <- estimate_method("FLEXOR", naturalGroupProp = true_parm$superPop$beta_z,
                                     S = common_args$S, Z = common_args$Z,
                                     X = common_args$X, Y = common_args$Y,
                                     B = common_args$B, num.random = common_args$num.random,
                                     outcome_model = common_args$outcome_model,
                                     parallel = common_args$parallel)
      output2.ic  <- do.call(estimate_method, c(list(method_name = "IC"),  common_args))
      output2.igo <- do.call(estimate_method, c(list(method_name = "IGO"), common_args))
      
      all_outputs <- list(FLEXOR = output2.f, IC = output2.ic, IGO = output2.igo)
      
      save(
        tt, overlapScaleInput, betaMin, betaMax, N.tilde, num.random, B, all_outputs,
        file = file.path(target.dir, paste0("tt_", tt, ".Rdata"))
      )
      
      cat("******************************\n")
      cat("** Finished tt =", tt, "scale =", overlapScaleInput, "**\n")
      cat("******************************\n")
      
    }, error = function(e) {
      cat("ERROR in tt =", tt, "scale =", overlapScaleInput, "\n")
      cat("Message:", e$message, "\n")
    })
  }
  
  invisible(target.dir)
}

# You can skip the following line of code and instead use intermediate outputs (R_data_scale_1) for part 3, otherwise run:
# set.seed(123)
# run_simulation(X, outcome_model = FALSE, overlapScaleInput = 1)

###### Part 3: collated_plots.R ######

run_collated_plots <- function(
    subfolder   = "Rdata_scale_1",
    indep.reps  = 250,
    names_methods = c("FLEXOR", "IC", "IGO"),
    prefix.txt  = "scale_1"
) {
  # Explicit namespace imports
  `%+%` <- function(a, b) paste0(a, b)
  
  # Helper: load 'all_outputs' from a specific .Rdata file
  fn.all_outputs <- function(tt) {
    file_to_load <- file.path(subfolder, paste0("tt_", tt, ".Rdata"))
    if (!file.exists(file_to_load)) {
      warning(paste("File not found:", file_to_load))
      return(NA)
    }
    env <- new.env()
    load(file_to_load, envir = env)
    if (exists("all_outputs", envir = env)) {
      return(env$all_outputs)
    } else {
      warning(paste("'all_outputs' object not found in", file_to_load))
      return(NA)
    }
  }
  
  # Helper: convert matrix to tidy data frame for ggplot
  fn.df <- function(mat.mt, dfLabel) {
    stopifnot(is.matrix(mat.mt), !is.null(rownames(mat.mt)))
    df <- data.frame(
      mat    = as.vector(t(mat.mt)),
      method = rep(rownames(mat.mt), each = indep.reps),
      stringsAsFactors = FALSE
    )
    names(df) <- c(dfLabel, "method")
    return(df)
  }
  
  # Helper: create and save boxplots
  fn.boxPlots <- function(df, plotTitle, yLab, ggTitle) {
    pdf(file = prefix.txt %+% "_" %+% plotTitle)
    plot1 <- ggplot2::ggplot(df, ggplot2::aes(
      x = forcats::fct_inorder(method),
      y = !!rlang::sym(names(df)[1]),
      fill = method
    )) +
      ggplot2::geom_boxplot(na.rm = TRUE) +
      ggplot2::ylab(yLab) +
      ggplot2::xlab("Method") +
      ggplot2::ggtitle(ggTitle) +
      ggplot2::scale_fill_brewer(palette = "Set1") +
      ggplot2::theme(
        axis.text    = ggplot2::element_text(size = 12),
        axis.title   = ggplot2::element_text(size = 14, face = "bold"),
        plot.title   = ggplot2::element_text(hjust = 0.5, size = 16, face = "bold"),
        legend.position = "none"
      )
    print(plot1)
    graphics.off()
  }
  
  # Helper: count replicates where FLEXOR outperforms both IC and IGO
  fn.FLEXORbetter <- function(mat) {
    valid_cols <- apply(mat, 2, function(col) {
      if (anyNA(col)) return(NA)
      col["FLEXOR"] < max(col[c("IC", "IGO")], na.rm = TRUE)
    })
    sum(valid_cols, na.rm = TRUE)
  }
  
  # Determine number of features B from tt = 1
  all_outputs_1 <- fn.all_outputs(tt = 1)
  B <- if (!is.null(all_outputs_1) && !is.null(all_outputs_1$FLEXOR$collatedOtherFeatures.mt)) {
    dim(all_outputs_1$FLEXOR$collatedOtherFeatures.mt)[2]
  } else {
    stop("Cannot determine number of features B from tt = 1.")
  }
  
  # Initialize storage matrices
  empty_mat <- array(NA, dim = c(length(names_methods), indep.reps),
                     dimnames = list(names_methods, NULL))
  ESS.mt                <- empty_mat
  true_collatedMean.mt  <- empty_mat
  var_collatedMean.mt   <- empty_mat
  absBias_collatedMean.mt <- empty_mat
  
  # Process each replicate
  for (tt in 1:indep.reps) {
    all_outputs <- fn.all_outputs(tt)
    
    if (is.null(all_outputs) || identical(all_outputs, NA) ||
        is.null(all_outputs$FLEXOR) || length(all_outputs$FLEXOR) == 0) {
      warning(paste("Skipping tt =", tt, "due to missing or invalid FLEXOR output."))
      next
    }
    
    for (method in names_methods) {
      if (!is.null(all_outputs[[method]]$percentESS))
        ESS.mt[method, tt] <- all_outputs[[method]]$percentESS
      
      boot_vals <- as.vector(all_outputs[[method]]$collatedOtherFeatures.mt)
      if (is.null(boot_vals)) next
      truth <- mean(boot_vals)
      true_collatedMean.mt[method, tt]    <- truth
      var_collatedMean.mt[method, tt]     <- var(boot_vals)
      absBias_collatedMean.mt[method, tt] <- mean(abs(boot_vals - truth))
    }
  }
  
  # Generate plots
  fn.boxPlots(fn.df(ESS.mt, "ESS"),
              plotTitle = "ESS.pdf",    yLab = "Percent ESS",        ggTitle = "Effective sample sizes")
  fn.boxPlots(fn.df(sqrt(var_collatedMean.mt), "SD"),
              plotTitle = "SD.pdf",     yLab = "Standard Deviation",  ggTitle = "Standard Deviation of WATE")
  fn.boxPlots(fn.df(absBias_collatedMean.mt, "AbsBias"),
              plotTitle = "AbsBias.pdf", yLab = "Absolute Bias",      ggTitle = "Absolute Bias of WATE")
  
  # FLEXOR comparison summary
  cat("FLEXOR better (abs bias):", fn.FLEXORbetter(absBias_collatedMean.mt), "\n")
  cat("FLEXOR better (variance):", fn.FLEXORbetter(var_collatedMean.mt), "\n")
  
  invisible(list(
    ESS     = ESS.mt,
    SD      = sqrt(var_collatedMean.mt),
    AbsBias = absBias_collatedMean.mt
  ))
}

# Run:
run_collated_plots(subfolder = "Rdata_scale_1", prefix.txt = "scale_1")


#################################################################
#### Supplementary codes: Additional features of the package #### 
### summary and print functions
# Stage I FLEXOR weights
class(output1)
summary(output1)
print(output1)

# Stage II
# FLEXOR
class(output2.f)
summary(output2.f)
print(output2.f)
# IC
class(output2.ic)
summary(output2.ic)
# IGO
class(output2.igo)
summary(output2.igo)

### plot() function for causal.estimate()
gridExtra::grid.arrange(plot(output2.f, y_limit = c(0,40)),
             plot(output2.igo, y_limit = c(0,40), color = "green"),
             plot(output2.ic, y_limit = c(0,40), color = "blue"),
             ncol=3)




