# Prepare data for the math-gender-confidence-gap project, last edited by HHS on Nov 24, 2026
# Clear workspace
rm(list = ls())

# function to calc weighted percentile
      wpct <- function(x, w) {
        out <- rep(NA_real_, length(x))
        ok  <- !is.na(x) & !is.na(w)
        xs  <- x[ok]; ws <- w[ok]

        wu    <- as.vector(rowsum(ws, xs))   
        below <- cumsum(wu) - wu            
        idx   <- match(xs, sort(unique(xs)))

        out[ok] <- 100 * (below[idx] + wu[idx] / 2) / sum(ws)
        out
      }


# Load libraries
library("DBI")
library("duckdb")
library("data.table")

# Path to data 
path_temp<-"/Users/hhs/Dropbox/Work/Projects/Ongoing/proj-w5-Gender gap in confidence in math/Analysis/Data/Temporary"
path_timss<-"/Users/hhs/Dropbox/Work/Data/TIMSS"



# Create a DuckDB connection 
con <- dbConnect(duckdb::duckdb())  

  # 2023 - grade 8
      t23_8 <- dbGetQuery(con, paste0(
           "SELECT 
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
                 (bsmMat01 + bsmMat02 + bsmMat03 + bsmMat04 + bsmMat05) / 5.0 AS math_score ,
                 bsmMat01 AS math_pv1,
                 bsmMat02 AS math_pv2,
                 bsmMat03 AS math_pv3,
                 bsmMat04 AS math_pv4,
                 bsmMat05 AS math_pv5,
                 IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD,
                 BSBM22A AS math_conf, 
                 BSBM23H AS math_prnts, 
                 BSBM23E AS math_job, 
                 SENWGT, 
                 CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2023-8' AS id_school_unique,
                 CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT) ||  '-2023-8' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_8_2023.parquet"), "' ",
           "WHERE IDCNTRY NOT IN (7841, 7842, 7843) 
                 AND BSBM22A IS NOT NULL 
                 AND bsmmat05 IS NOT NULL"
      ))
  # 2023 - grade 4
      t23_4 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
             ASBM05A AS math_conf,
             (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
              ASMMAT01 AS math_pv1,
              ASMMAT02 AS math_pv2,
              ASMMAT03 AS math_pv3,
              ASMMAT04 AS math_pv4,
              ASMMAT05 AS math_pv5,
             IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD,SENWGT,
                      CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2023-4' AS id_school_unique,
             CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT ) ||  '-2023-4' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_4_2023.parquet"), "'
           WHERE IDCNTRY NOT IN (9132, 9133, 7842, 7841, 7843)
             AND ASBM05A IS NOT NULL
             AND ASMMAT05 IS NOT NULL"
      ))
      
  # 2019 - grade 8
      t19_8 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
           IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           BSBM19A AS math_conf,
           BSBM19G AS math_tch,
           BSBM20H AS math_prnts,
           BSBM20E AS math_job,
          BSMMAT01 AS math_pv1,
          BSMMAT02 AS math_pv2,
          BSMMAT03 AS math_pv3,
          BSMMAT04 AS math_pv4,
          BSMMAT05 AS math_pv5,
          (BSMMAT01 + BSMMAT02 + BSMMAT03 + BSMMAT04 + BSMMAT05) / 5.0 AS math_score,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2019-8' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2019-8' AS id_stud_unique 
       FROM '", file.path(path_timss, "timss_8_2019.parquet"), "'
       WHERE IDCNTRY NOT IN (9132, 9133, 643001, 724005, 710003, 710004, 7842, 7841)
         AND BSBM19A IS NOT NULL
         AND BSMMAT05 IS NOT NULL"
      ))
      
  # 2019 - grade 4
      t19_4 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
          IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           ASBM05A AS math_conf,
           ASBM05G AS math_tch,
          ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
           (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
                    CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2019-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2019-4' AS id_stud_unique 
         FROM '", file.path(path_timss, "timss_4_2019.parquet"), "'
         WHERE IDCNTRY NOT IN (9132, 9133, 643001, 724005, 710003, 710004, 7842, 7841)
           AND ASBM05A IS NOT NULL
           AND ASMMAT05 IS NOT NULL"
      ))
      
  # 2015 - grade 8     
      t15_8 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
             IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
             BSBM19A AS math_conf,
             BSBM19G AS math_tch,
             BSBM20H AS math_prnts,
             BSBM20E AS math_job,
            BSMMAT01 AS math_pv1,
          BSMMAT02 AS math_pv2,
          BSMMAT03 AS math_pv3,
          BSMMAT04 AS math_pv4,
          BSMMAT05 AS math_pv5,
             (BSMMAT01 + BSMMAT02 + BSMMAT03 + BSMMAT04 + BSMMAT05) / 5.0 AS math_score,
                   CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2015-8' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2015-8' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_8_2015.parquet"), "'
           WHERE IDCNTRY NOT IN (32001, 9132, 9133, 5784, 5788, 7842, 7841)
             AND BSBM19A IS NOT NULL
             AND BSMMAT05 IS NOT NULL"
      ))
    # 2015 - grade 4
      t15_4 <-dbGetQuery(con, paste0(
        "SELECT
                          CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
             IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
             ASBM03A AS math_conf,
             ASBM03G AS math_tch,
          ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
             (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
                       CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2015-4' AS id_school_unique,
              CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2015-4' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_4_2015.parquet"), "'
           WHERE IDCNTRY NOT IN (32001, 9132, 9133, 5784, 5788, 7842, 7841)
             AND ASBM03A IS NOT NULL
             AND ASMMAT05 IS NOT NULL"
      ))
  # 2011 - grade 8
      t11_8 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
             IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
             BSBM16A AS math_conf,
             BSBM16H AS math_tch,
             BSBM16N AS math_job,
                       BSMMAT01 AS math_pv1,
          BSMMAT02 AS math_pv2,
          BSMMAT03 AS math_pv3,
          BSMMAT04 AS math_pv4,
          BSMMAT05 AS math_pv5,
             (BSMMAT01 + BSMMAT02 + BSMMAT03 + BSMMAT04 + BSMMAT05) / 5.0 AS math_score,
                      CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2011-8' AS id_school_unique,
             CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2011-8' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_8_2011.parquet"), "'
           WHERE IDCNTRY NOT IN (9134, 9132, 9133, 7842, 7841, 10400, 11100, 10800, 10900, 11200, 11800, 12500, 12700, 13700)
             AND BSBM16A IS NOT NULL
             AND BSMMAT05 IS NOT NULL"
      ))
  # 2011 - grade 4
      t11_4 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
            IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           ASBM03A AS math_conf,
           ASBM03F AS math_tch,
          ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
           (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
                   CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2011-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2011-4' AS id_stud_unique 
         FROM '", file.path(path_timss, "timss_4_2011.parquet"), "'
         WHERE IDCNTRY NOT IN (9134, 9132, 9133, 7842, 7841, 10400, 11100, 10800, 10900, 11200, 11800, 12500, 12700, 13700)
           AND ASBM03A IS NOT NULL
           AND ASMMAT05 IS NOT NULL"
      )) 

  # 2007 - grade 8
      t07_8 <- dbGetQuery(con, paste0(
        "SELECT
                 CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
          IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           BS4MAWEL AS math_conf,
          BSMMAT01 AS math_pv1,
          BSMMAT02 AS math_pv2,
          BSMMAT03 AS math_pv3,
          BSMMAT04 AS math_pv4,
          BSMMAT05 AS math_pv5,
           (BSMMAT01 + BSMMAT02 + BSMMAT03 + BSMMAT04 + BSMMAT05) / 5.0 AS math_score,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2007-8' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2007-8' AS id_stud_unique 
         FROM '", file.path(path_timss, "timss_8_2007.parquet"), "'
         WHERE IDCNTRY NOT IN (9134, 3724, 9135, 7841, 12500, 12700, 9132, 9133)
           AND BS4MAWEL IS NOT NULL
           AND BSMMAT05 IS NOT NULL"
      ))
      
  # 2007 - grade 4
      t07_4 <- dbGetQuery(con, paste0(
        "SELECT
                          CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
              IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
             AS4MAWEL AS math_conf,
          ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
             (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
                       CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2007-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2007-4' AS id_stud_unique 
           FROM '", file.path(path_timss, "timss_4_2007.parquet"), "'
           WHERE IDCNTRY NOT IN (9134, 3724, 9135, 7841, 12500, 12700, 9132, 9133)
             AND AS4MAWEL IS NOT NULL
             AND ASMMAT05 IS NOT NULL"
      ))  
  # 2003 - grade 8
      t03_8 <- dbGetQuery(con, paste0(
        "SELECT
                      CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
           IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           BSBMTWEL AS math_conf,
           BSBMAJOB AS math_job,
                     BSMMAT01 AS math_pv1,
          BSMMAT02 AS math_pv2,
          BSMMAT03 AS math_pv3,
          BSMMAT04 AS math_pv4,
          BSMMAT05 AS math_pv5,
           (BSMMAT01 + BSMMAT02 + BSMMAT03 + BSMMAT04 + BSMMAT05) / 5.0 AS math_score,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2003-8' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2003-8' AS id_stud_unique 
         FROM '", file.path(path_timss, "timss_8_2003.parquet"), "'
         WHERE IDCNTRY NOT IN (3724, 11800, 9132, 9133)
           AND BSBMTWEL IS NOT NULL
           AND BSMMAT05 IS NOT NULL"
      ))
  # 2003 - grade 4     
      t03_4 <- dbGetQuery(con, paste0(
        "SELECT
                         CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
            IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD, SENWGT,
           ASBMTWEL AS math_conf,
                    ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
            (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2003-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2003-4' AS id_stud_unique 
         FROM '", file.path(path_timss, "timss_4_2003.parquet"), "'
         WHERE IDCNTRY NOT IN (11800, 9132, 9133)
           AND ASBMTWEL IS NOT NULL
           AND ASMMAT05 IS NOT NULL"
      ))
    
# TIMSS and PIRLS 2011
      tp_4_math <- dbGetQuery(con, paste0(
        "SELECT
                       CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
           ASBM03A AS math_conf,
           ASBM03F AS math_tch,
           ASMMAT01 AS math_pv1,
          ASMMAT02 AS math_pv2,
          ASMMAT03 AS math_pv3,
          ASMMAT04 AS math_pv4,
          ASMMAT05 AS math_pv5,
           (ASMMAT01 + ASMMAT02 + ASMMAT03 + ASMMAT04 + ASMMAT05) / 5.0 AS math_score,
           IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD,SENWGT,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2011-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2011-4' AS id_stud_unique 
         FROM '", file.path(path_timss, "TP_2011.parquet"), "'
         WHERE IDCNTRY NOT IN (9133, 7842, 7841)
           AND ITSEX IS NOT NULL
           AND ASBM03A IS NOT NULL
           AND ASMMAT05 IS NOT NULL"
      ))
      tp_4_reading <- dbGetQuery(con, paste0(
        "SELECT
                        CASE     WHEN ITSEX = 1 THEN 'Girls'
                          WHEN ITSEX = 2 THEN 'Boys'
                          END AS gender,
         ASBR08A AS read_conf,
         ASBR08F AS read_tch,
         ASBR09C AS read_prnts,
          ASRREA01 AS read_pv1,
          ASRREA02 AS read_pv2,
          ASRREA03 AS read_pv3,
          ASRREA04 AS read_pv4,
          ASRREA05 AS read_pv5,
         (ASRREA01 + ASRREA02 + ASRREA03 + ASRREA04 + ASRREA05) / 5.0 AS read_score,
         IDCNTRY, IDSCHOOL, IDCLASS, IDSTUD,SENWGT,
          CAST(IDCNTRY AS TEXT) || '_' || CAST(IDSCHOOL AS TEXT) || '_2011-4' AS id_school_unique,
          CAST(IDCNTRY AS TEXT) || CAST(IDSTUD AS TEXT)  ||  '-2011-4' AS id_stud_unique 
       FROM '", file.path(path_timss, "TP_2011.parquet"), "'
       WHERE IDCNTRY NOT IN (9133, 7842, 7841)
         AND ITSEX IS NOT NULL
         AND ASBR08A IS NOT NULL
         AND ASRREA05 IS NOT NULL"
      ))
      
      
# close connection
      dbDisconnect(con)  
      rm(con)
# Clean datasets
    
      # List of datasets
      datasets_main <- list(
        t23_8 = t23_8, t23_4 = t23_4, t19_8 = t19_8, t19_4 = t19_4,
        t15_8 = t15_8, t15_4 = t15_4, t11_8 = t11_8, t11_4 = t11_4,
        t07_8 = t07_8, t07_4 = t07_4, t03_8 = t03_8, t03_4 = t03_4,
        tp_4_math =tp_4_math
      )
      
      # Process each dataset
      for (name in names(datasets_main)) {
        dt <- copy(as.data.table(datasets_main[[name]]))
        # Filter for valid cases
        dt <- dt[!is.na(gender) & !is.na(math_conf) & !is.na(math_score)]
        # Compute standardized score
              # Weighted percentile
        vars <- c("math_score", paste0("math_pv", 1:5))
        newv <- c("scoreperc",  paste0("scoreperc_pv", 1:5))
        dt[, (newv) := lapply(.SD, wpct, w = SENWGT), by = IDCNTRY, .SDcols = vars]
        dt[, SENWGT := SENWGT / sum(SENWGT, na.rm = TRUE), by = IDCNTRY]   # ny
        # Clean up
        assign(paste0(name), dt, envir = .GlobalEnv)
      }
 
# Clean reading in grade 4      
      dt<-setDT(tp_4_reading)
      # Filter for valid cases
      dt <- dt[!is.na(gender) & !is.na(read_conf) & !is.na(read_score)]
      # Weighted percentile
      vars <- c("read_score", paste0("read_pv", 1:5))
      newv <- c("scoreperc",  paste0("scoreperc_pv", 1:5))
      dt[, (newv) := lapply(.SD, wpct, w = SENWGT), by = IDCNTRY, .SDcols = vars]
      dt[, SENWGT := SENWGT / sum(SENWGT, na.rm = TRUE), by = IDCNTRY]   
      tp_4_reading<-dt
# Combine datasets 
      # Create list of 4th grade datasets with their respective years
      math_4_list <- list(
        "2003" = t03_4,
        "2007" = t07_4,
        "2011" = t11_4,
        "2015" = t15_4,
        "2019" = t19_4,
        "2023" = t23_4
      )
      # Create list of 8th grade datasets with their respective years
      math_8_list <- list(
        "2003" = t03_8,
        "2007" = t07_8,
        "2011" = t11_8,
        "2015" = t15_8,
        "2019" = t19_8,
        "2023" = t23_8
      )
      # Function to append year column and combine
      bind_with_year <- function(dt_list) {
        rbindlist(
          lapply(names(dt_list), function(year) {
            dt <- copy(as.data.table(dt_list[[year]]))
            dt[, year := as.integer(year)]
            return(dt)
          }),
          use.names = TRUE, fill = TRUE
        )
      }
      
      # Final combined datasets
      df_math_4 <- bind_with_year(math_4_list)
      df_math_8 <- bind_with_year(math_8_list)
      # Clean up 
      rm(datasets_main,dt,math_4_list,math_8_list,list =c(ls(pattern = "^t0"),ls(pattern = "^t1"),ls(pattern = "^t2")),
              name,bind_with_year,path_timss)

      # Save data
      save(df_math_4, file=paste0(path_temp,"/df_math_4.Rdata"))
      save(df_math_8, file=paste0(path_temp,"/df_math_8.Rdata"))
      save(tp_4_math, file=paste0(path_temp,"/df_math_tp4.Rdata"))
      save(tp_4_reading, file=paste0(path_temp,"/df_read_tp4.Rdata"))