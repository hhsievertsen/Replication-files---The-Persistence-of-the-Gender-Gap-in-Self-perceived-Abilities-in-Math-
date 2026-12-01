# Create figure A4 for math-gender-confidence-gap project, last edited by HHS on November 17, 2026
# Clear workspace
rm(list = ls())

# Bootstrap settings
set.seed(1909)
n_boot <-500

# Load libraries
library("modelsummary")
library("tidyverse")
library("fixest")
library("tictoc")

library("patchwork")

# Start timer
tic(paste("Bootstrap with ", n_boot, " iterations:"))
# Specify working directory
# setwd() removed for portability - run with the repo root as working directory
if (!file.exists("data")) stop("run this from the repo root")
# Path to data 
path_temp <- "data"
path_out<-"output"

# Load data
load(paste0(path_temp,"/df_math_4.Rdata"))
load(paste0(path_temp,"/df_math_8.Rdata"))
load(paste0(path_temp,"/df_read_tp4.Rdata"))
df_math_4$grade=4
df_math_8$grade=8
# Get number of unique countries and individuals
  df_all<-rbind(df_math_4,df_math_8, fill=TRUE)
  length(unique(df_all$id_stud_unique))
  length(unique(df_all$IDCNTRY))




# Define bootstrap function
  # Function to run regression on each PV
  compute_estimates <- function(data,abovemedian) {
    results <- list()
    medvar=abovemedian+1
        for (pv in 1:5) {
          score_var <- paste0("scoreperc_pv", pv)
          dat_sub <-  data[data[[paste0("group", pv)]] == medvar, ]
          reg <- feols(
            as.formula(paste0("mathconfidence ~ female + ", score_var, " | id_school_unique")),
            data = dat_sub,
            weights=dat_sub$SENWGT,
            cluster = "IDCNTRY",
            notes = FALSE
          )
          results[[length(results) + 1]] <- data.frame(
            pv    = pv,
            beta  = coef(reg)["female"]
          )
        }
    bind_rows(results) %>%
      summarize(beta = mean(beta, na.rm = TRUE), .groups = "drop")
  }
bs <- function(data, abovemedian){
  rundata   <- data
  countries <- unique(rundata$IDCNTRY)
  rows      <- split(seq_len(nrow(rundata)), rundata$IDCNTRY)   # uafhængig af b
  boot_results <- vector("list", n_boot)

  for (b in seq_len(n_boot)) {
    boot_countries <- sample(countries, length(countries), replace = TRUE)
    idx       <- rows[as.character(boot_countries)]
    boot_data <- rundata[unlist(idx), ]
    boot_data$id_school_unique <- paste0(boot_data$id_school_unique, "_",
                                         rep(seq_along(boot_countries), lengths(idx)))
    boot_results[[b]] <- compute_estimates(boot_data, abovemedian) %>% mutate(rep = b)
    print(b)
  }

  boot_df <- bind_rows(boot_results)
  boot_results <- boot_df %>%
    summarize(beta_boot = mean(beta, na.rm = TRUE),
              se_boot   = sd(beta, na.rm = TRUE), .groups = "drop")

  return(list(beta = compute_estimates(data, abovemedian)$beta,
              se   = boot_results$se_boot))
}
# Create Figure 2
    # Define regression data 
      # Identify balanced sample
        df_math_4 <- df_math_4 %>%
            group_by(IDCNTRY) %>%
            mutate(balanced = as.integer(length(unique(year)) == length(unique(df_math_4$year))),
                   mathconfidence=ifelse(math_conf%in%c(1,2),1,0),
                   female=ifelse(gender=="Girls",1,0),
                   grade=4)%>%
            ungroup()

        df_math_8 <- df_math_8 %>%
            group_by(IDCNTRY) %>%
            mutate(balanced = as.integer(length(unique(year)) == length(unique(df_math_8$year))),
                   mathconfidence=ifelse(math_conf%in%c(1,2),1,0),
                   female=ifelse(gender=="Girls",1,0),
                   grade=8) %>%
          ungroup()
              # Define above and below median
     split_median <- function(d) {
  for (pv in 1:5)
    d[[paste0("group", pv)]] <- ifelse(d[[paste0("scoreperc_pv", pv)]] > 50, 2L, 1L)
  d
}
df_math_4 <- split_median(df_math_4)
df_math_8 <- split_median(df_math_8)
        regdata<-bind_rows(df_math_4,df_math_8)
 
    # Define dataset for results
      high <- c(0,1)
      grades <- c(4,8)
      high<-c(0,1)
      balanced <- c(0, 1)
      years <- c(2023, 2019, 2015, 2011, 2007, 2003)
      results <- expand.grid(grade = grades,high=high,balanced = balanced,years=years, stringsAsFactors = FALSE)
      results$beta=NA
      results$se=NA

    # Run regressions
      for (y in years){
          for (b in balanced){
            for (g in grades){
              for (h in high){
                # Regress
               reg<-bs(regdata%>%filter(
                                      year==y,
                                      balanced==b,
                                      grade==g),h)
              # Save
               results$beta[results$years == y & 
                              results$grade == g & 
                              results$high==h &
                              results$balanced == b] <- reg$beta
               results$se[results$years == y & 
                              results$grade == g & 
                            results$high==h &
                              results$balanced == b] <- reg$se
                      print(paste("Year",y, "balanced ", b, "grade", g,"high."))
              }
            }
          }
          
      }
      
      # Define plot function
      create_plot <- function(g,h, title,remove_y_axis=FALSE) {
        plotdata<-  results%>%filter(grade==g,high==h)%>%mutate(balanced=ifelse(balanced==1,"Balanced","Unbalanced"),
                                                       ymax=beta+1.96*se,ymin=beta-1.96*se)%>%
                    filter(balanced=="Unbalanced")
        ggplot(plotdata,
               aes(x=years,y=beta, ymin = ymin,ymax=ymax)) +
          geom_line( size = 0.8, color = "black") +
          geom_point(, size = 2, color = "black") +
          geom_errorbar(  color = "black",width=0.5) +
          scale_x_continuous(breaks = results$years) +
          coord_cartesian(ylim = c(-0.10, 0.025)) +
          geom_hline(yintercept = 0,alpha=0.5)+
          labs(y = if (!remove_y_axis) "Gender Difference" else NULL, x = "", title = title, linetype = "") +
          theme_minimal() +
          theme(
            text = element_text(family = "serif"),
            legend.position = if (!remove_y_axis) "none" else "bottom",
            axis.title.y = if (remove_y_axis) element_blank() else element_text(hjust = 1, size = 14),
            axis.text.y = if (remove_y_axis) element_blank() else element_text(size = 12)    )
      }

      # Create plots
      plot8low<-create_plot(8,0,"8th Grade: test score <median")
      plot8high<-create_plot(8,1,"8th Grade: test score >median",TRUE)

      # Combine plots 
      main_graph <- (plot8low | plot8high) +
        plot_annotation(
          title = NULL,
          caption = "",
          theme = theme(
            text = element_text(family = "serif"),
            axis.title.x = element_text(size = 12, family = "serif"),
            axis.text.x = element_text(size = 12, family = "serif"),    )
        ) +
        plot_layout(axis_titles = "collect")
      # Save chart
      print(main_graph)
      ggsave(paste0(path_out,"/Figure_A4.png"),
             width = 10, 
             height = 6, 
             dpi = 300               
      )
      
  save(results,file=paste0(path_temp,"/df_results_figure_A4.Rdata"))      
toc()

             
                
            