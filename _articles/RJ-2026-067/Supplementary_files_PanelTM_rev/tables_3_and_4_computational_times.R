library(PanelTM)
library(here)

# ============================================================
# Tables 3 and 4: Computational times for PanelTM
# ============================================================

n_vals <- c(20, 20, 50, 50, 100)
T_vals <- c(20, 50, 20, 50, 20)

B_rep <- 10
J_val <- 1
seed0 <- 1

boot_rep <- c(100,250,500)

# -----------------------------------------------------------------

times_db <- data.frame()
times_test <- data.frame()

for (i in 1:length(n_vals)) {

   n_i <- n_vals[i]
   T_i <- T_vals[i]  
   CP_i <- ceiling(T_i / 2)
    
    sims <- simptm(
      n = n_i,
      T. = T_i,
      J = J_val,
      CP = CP_i,
      gamma = c(3),
      phi_c = matrix(c(0.5, 5), nrow = 1, byrow = TRUE),
      phi_X = matrix(c(0.8, -0.7), nrow = 1, byrow = TRUE),
      sigmau = 1,
      parAR = 0.2,
      B = B_rep,
      seedstart = seed0
    )

	seed0 <- seed0+1
        
    for (rep_i in seq_along(sims@simulation)) {
      
      data_i <- sims@simulation[[rep_i]]
      
      # ptm3 without linearity test
      start_ptm3 <- Sys.time()
      
      est_ptm3 <- ptm3(
        data_i,
        nameI = "i",
        nameT = "t",
        nameJ = "j",
        nameY = "Y",
        nameXexo = "X1",
        test.lin = FALSE
      )
      
      end_ptm3 <- Sys.time()
      time_ptm3 <- as.numeric(difftime(end_ptm3, start_ptm3, units = "secs"))


	# ptm3 with bootstrap linearity test
	if(n_i ==20 & T_i ==20){
		for(n_b in boot_rep){

		      start_ptm3_test <- Sys.time()
      
		      est_ptm3_test <- ptm3(
		        data_i,
		        nameI = "i",
		        nameT = "t",
		        nameJ = "j",
		        nameY = "Y",
		        nameXexo = "X1",
		        test.lin = TRUE,
			  B = n_b
		      )
      
		      end_ptm3_test <- Sys.time()
		      time_ptm3_test <- as.numeric(difftime(end_ptm3_test, start_ptm3_test, units = "secs"))

		      times_test <- rbind(
		        times_test,
		        data.frame(
		          n = n_i,
		          T = T_i,
		          CP = CP_i,
	      	    rep = rep_i,
			    B_boot = n_b,
		     	    ptm3_time_test = time_ptm3_test
  	      	    )
  	    		)
		      write.csv(times_test, file = here("relative_process_times_test.csv"), row.names = FALSE)

		}
	}      

      times_db <- rbind(
        times_db,
        data.frame(
          n = n_i,
          T = T_i,
          CP = CP_i,
          rep = rep_i,
          ptm3_time = time_ptm3
        )
      )
	      
      write.csv(times_db, file = here("relative_process_times.csv"), row.names = FALSE)
    }
}

library(dplyr)
library(tidyr)


# ============================================================
# Summary: ptm3 (no bootstrap linearity test)
# ============================================================

mean_ptm3 <- aggregate(times_db$ptm3_time,
                       by = list(times_db$n, times_db$T),
                       FUN = mean)

se_ptm3 <- aggregate(times_db$ptm3_time,
                     by = list(times_db$n, times_db$T),
                     FUN = function(x) sd(x) / sqrt(length(x)))

mean_ptm3$x/mean_ptm3$x[1]


# ============================================================
# Summary: ptm3 with bootstrap linearity test
# ============================================================

mean_ptm3_test <- aggregate(times_test$ptm3_time,
                       by = list(times_test$B_boot),
                       FUN = mean)

se_ptm3_test <- aggregate(times_test$ptm3_time,
                     by = list(times_test$B_boot),
                     FUN = function(x) sd(x) / sqrt(length(x)))

mean_ptm3_test$x/mean_ptm3$x[1]
