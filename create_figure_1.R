# Create figure 1 for the math-gender-confidence-gap project, last edited by HHS on November 17, 2026
# Clear workspace
rm(list = ls())

# Load libraries
library("modelsummary")
library("tidyverse")
library("fixest")
library("patchwork")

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
  
  
# Create Figure 1
  
  # Define Plot function 
  generate_plot <- function(data, grade, y_label_positions) {
    plotdata <- data
    # Prepare data to long format
      plotdata <- plotdata%>%
        pivot_longer(cols=starts_with("scoreperc_pv"),names_to="PV",values_to = "Value")
    # Calculate statistic for each PV
    plotdata <- plotdata %>%
          mutate(y_conf = ifelse(math_conf %in% c(1, 2), 1, 0),
                x_perc = round(Value, 1)) %>%
          group_by(x_perc, gender, year, PV) %>%
          summarise(y = weighted.mean(y_conf, SENWGT), .groups = "drop") %>%
          group_by(x_perc, gender, year) %>%
          summarise(y = mean(y), .groups = "drop") %>%                 # across PV, within cycle
          group_by(x_perc, gender) %>%
          summarise(y = mean(y), n_years = n_distinct(year), .groups = "drop")  # across cycles

      # Create chart
          ggplot(data = plotdata, aes(x = x_perc, y = y, color = gender, shape = gender)) +
            geom_point(alpha = 0.2, size = 0.8) +  
            geom_smooth(method = "loess", se = FALSE, linewidth = 1) +
            labs(
              title = paste(grade, "grade"),
              y = "Share agreeing to 'I usually do well in mathematics'",
              x = "National test score percentile in mathematics"
            ) +
            scale_y_continuous(, 
              labels = scales::label_percent(accuracy = 1) 
            ) +
             coord_cartesian(ylim = c(0.4, 1))+
            scale_color_manual(values = c("Boys" = "#E69F00", "Girls" = "#009E73")) +  
            scale_shape_manual(values = c("Boys" = 19, "Girls" = 15)) +  
            theme_minimal(base_size = 14) +
            theme(
              plot.title = element_text(size = 16, hjust = 0, family = "serif"), 
              axis.title.y = element_text(size = 12, family = "serif"),
              axis.text.y = element_text(size = 12, family = "serif"),
              axis.text.x = element_text(size = 12, family = "serif"), 
              legend.position = "none", 
              text = element_text(family = "serif")
            )+
            geom_text(data = plotdata %>% filter(gender == "Boys"), 
                      aes(x = 50, y = y_label_positions["Boys"], label = "Boys"), 
                      color = "#E69F00", size = 5, hjust = 0, family = "serif") +
            geom_text(data = plotdata %>% filter(gender == "Girls"), 
                      aes(x = 62, y = y_label_positions["Girls"], label = "Girls"), 
                      color = "#009E73", size = 5, hjust = 0, family = "serif")
    }

            
    # Generate plot for each grade 
      # Grade 8 
      plot_8g <- generate_plot(
        data = df_math_8,
        grade = "8th",
        y_label_positions = c("Boys" = 0.85, "Girls" = 0.70)
      )
   # Grade 4
      plot_4g <- generate_plot(
        data = df_math_4,
        grade = "4th",
        y_label_positions = c("Boys" = 0.97, "Girls" = 0.80)
      )
      

   # Combine plots 
    main_graph <- (plot_4g | plot_8g) +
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
      ggsave(paste0(path_out,"/Figure_1.png"),
           width = 10, 
           height = 6, 
           dpi = 300               
    )
      