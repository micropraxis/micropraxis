# linda / output format / without random effects / formats a single fixed-effect coefficient

    Code
      snapshot_format(y)
    Output
      $compositional_bias
            day 
      0.0532657 
      
      $differential_abundance
      $differential_abundance$day
                base_mean log_fold_change log_fold_change_standard_error   statistic
      feature_1    296051    -0.053331600                       0.175270 -0.30428200
      feature_2    258547     0.000538239                       0.170883  0.00314975
      feature_3    221655     0.065643700                       0.194935  0.33674700
      feature_4    223748    -0.225913000                       0.175955 -1.28393000
                 p_value adjusted_p_value degrees_of_freedom
      feature_1 0.763431         0.997512                 25
      feature_2 0.997512         0.997512                 25
      feature_3 0.739118         0.997512                 25
      feature_4 0.210939         0.843758                 25
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      attr(,"micropraxis_major_version")
      [1] 1
      attr(,"micropraxis_provenance")
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = ~day, random_effects = NULL, p_adjustment_method = "BH") 

# linda / output format / without random effects / formats multiple coefficients from one categorical predictor

    Code
      snapshot_format(y)
    Output
      $compositional_bias
         doseLow doseMedium 
       -0.662171  -0.275755 
      
      $differential_abundance
      $differential_abundance$doseLow
                base_mean log_fold_change log_fold_change_standard_error  statistic
      feature_1    253090       1.3223500                       0.394313  3.3535400
      feature_2    323977      -0.1297310                       0.387319 -0.3349460
      feature_3    274497      -0.0437772                       0.459716 -0.0952265
      feature_4    148436       1.4998500                       0.395211  3.7950600
                    p_value adjusted_p_value degrees_of_freedom
      feature_1 0.002642320       0.00528463                 24
      feature_2 0.740576000       0.92492600                 24
      feature_3 0.924926000       0.92492600                 24
      feature_4 0.000882926       0.00353170                 24
      
      $differential_abundance$doseMedium
                base_mean log_fold_change log_fold_change_standard_error statistic
      feature_1    253090       0.1559560                       0.394313  0.395512
      feature_2    323977      -0.0469497                       0.387319 -0.121217
      feature_3    274497      -0.0819425                       0.459716 -0.178246
      feature_4    148436       1.0759600                       0.395211  2.722490
                  p_value adjusted_p_value degrees_of_freedom
      feature_1 0.6959590        0.9045280                 24
      feature_2 0.9045280        0.9045280                 24
      feature_3 0.8600260        0.9045280                 24
      feature_4 0.0118772        0.0475087                 24
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      attr(,"micropraxis_major_version")
      [1] 1
      attr(,"micropraxis_provenance")
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = ~dose, random_effects = NULL, p_adjustment_method = "BH") 

# linda / output format / without random effects / formats coefficients from multiple fixed-effect predictors

    Code
      snapshot_format(y)
    Output
      $compositional_bias
             day    doseLow doseMedium 
       0.0532657 -0.6621710 -0.2757550 
      
      $differential_abundance
      $differential_abundance$day
                base_mean log_fold_change log_fold_change_standard_error  statistic
      feature_1    253090    -0.053331600                       0.167572 -0.3182600
      feature_2    323977     0.000538239                       0.164218  0.0032776
      feature_3    274497     0.065643700                       0.193787  0.3387410
      feature_4    148436    -0.225913000                       0.164051 -1.3770900
                 p_value adjusted_p_value degrees_of_freedom
      feature_1 0.753160         0.997413                 23
      feature_2 0.997413         0.997413                 23
      feature_3 0.737878         0.997413                 23
      feature_4 0.181739         0.726957                 23
      
      $differential_abundance$doseLow
                base_mean log_fold_change log_fold_change_standard_error  statistic
      feature_1    253090       1.3223500                       0.402794  3.2829300
      feature_2    323977      -0.1297310                       0.394730 -0.3286580
      feature_3    274497      -0.0437772                       0.465807 -0.0939814
      feature_4    148436       1.4998500                       0.394328  3.8035500
                    p_value adjusted_p_value degrees_of_freedom
      feature_1 0.003261430       0.00652287                 23
      feature_2 0.745388000       0.92593800                 23
      feature_3 0.925938000       0.92593800                 23
      feature_4 0.000915139       0.00366056                 23
      
      $differential_abundance$doseMedium
                base_mean log_fold_change log_fold_change_standard_error statistic
      feature_1    253090       0.1559560                       0.402794  0.387185
      feature_2    323977      -0.0469497                       0.394730 -0.118941
      feature_3    274497      -0.0819425                       0.465807 -0.175915
      feature_4    148436       1.0759600                       0.394328  2.728590
                  p_value adjusted_p_value degrees_of_freedom
      feature_1 0.7021790        0.9063540                 23
      feature_2 0.9063540        0.9063540                 23
      feature_3 0.8619000        0.9063540                 23
      feature_4 0.0119749        0.0478997                 23
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      attr(,"micropraxis_major_version")
      [1] 1
      attr(,"micropraxis_provenance")
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = ~day + dose, random_effects = NULL, p_adjustment_method = "BH") 

# linda / output format / with random effects / formats mixed-model results consistently with fixed-effect results

    Code
      snapshot_format(y)
    Output
      $compositional_bias
             day    doseLow doseMedium 
       0.0532657 -0.6621710 -0.2757550 
      
      $differential_abundance
      $differential_abundance$day
                base_mean log_fold_change log_fold_change_standard_error  statistic
      feature_1    253090    -0.053331600                       0.167572 -0.3182600
      feature_2    323977     0.000538239                       0.164218  0.0032776
      feature_3    274497     0.065643700                       0.183305  0.3581120
      feature_4    148436    -0.225913000                       0.119282 -1.8939500
                  p_value adjusted_p_value degrees_of_freedom
      feature_1 0.7541640         0.997423                 17
      feature_2 0.9974230         0.997423                 17
      feature_3 0.7246680         0.997423                 17
      feature_4 0.0753771         0.301508                 17
      
      $differential_abundance$doseLow
                base_mean log_fold_change log_fold_change_standard_error  statistic
      feature_1    253090       1.3223500                       0.402794  3.2829300
      feature_2    323977      -0.1297310                       0.394730 -0.3286580
      feature_3    274497      -0.0437772                       0.530740 -0.0824833
      feature_4    148436       1.4998500                       0.602614  2.4889000
                  p_value adjusted_p_value degrees_of_freedom
      feature_1 0.0167611        0.0670444                  6
      feature_2 0.7535820        0.9369450                  6
      feature_3 0.9369450        0.9369450                  6
      feature_4 0.0472323        0.0944647                  6
      
      $differential_abundance$doseMedium
                base_mean log_fold_change log_fold_change_standard_error statistic
      feature_1    253090       0.1559560                       0.402794  0.387185
      feature_2    323977      -0.0469497                       0.394730 -0.118941
      feature_3    274497      -0.0819425                       0.530740 -0.154393
      feature_4    148436       1.0759600                       0.602614  1.785480
                 p_value adjusted_p_value degrees_of_freedom
      feature_1 0.711981         0.909204                  6
      feature_2 0.909204         0.909204                  6
      feature_3 0.882362         0.909204                  6
      feature_4 0.124428         0.497714                  6
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear mixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      $fit_diagnostics$singular_count
      [1] 0
      
      $fit_diagnostics$convergence_count
      [1] 0
      
      $fit_diagnostics$warning_messages
      character(0)
      
      
      attr(,"micropraxis_major_version")
      [1] 1
      attr(,"micropraxis_provenance")
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = ~day + dose, random_effects = ~1 | subject, p_adjustment_method = "BH") 

# linda / output format / as.data.frame / outputs tidy data frame, e.g., for ggplot2

    Code
      y_df
    Output
         feature_id       term base_mean log_fold_change
      1   feature_1        day    253090    -0.053331600
      2   feature_2        day    323977     0.000538239
      3   feature_3        day    274497     0.065643700
      4   feature_4        day    148436    -0.225913000
      5   feature_1    doseLow    253090     1.322350000
      6   feature_2    doseLow    323977    -0.129731000
      7   feature_3    doseLow    274497    -0.043777200
      8   feature_4    doseLow    148436     1.499850000
      9   feature_1 doseMedium    253090     0.155956000
      10  feature_2 doseMedium    323977    -0.046949700
      11  feature_3 doseMedium    274497    -0.081942500
      12  feature_4 doseMedium    148436     1.075960000
         log_fold_change_standard_error  statistic   p_value adjusted_p_value
      1                        0.167572 -0.3182600 0.7541640        0.9974230
      2                        0.164218  0.0032776 0.9974230        0.9974230
      3                        0.183305  0.3581120 0.7246680        0.9974230
      4                        0.119282 -1.8939500 0.0753771        0.3015080
      5                        0.402794  3.2829300 0.0167611        0.0670444
      6                        0.394730 -0.3286580 0.7535820        0.9369450
      7                        0.530740 -0.0824833 0.9369450        0.9369450
      8                        0.602614  2.4889000 0.0472323        0.0944647
      9                        0.402794  0.3871850 0.7119810        0.9092040
      10                       0.394730 -0.1189410 0.9092040        0.9092040
      11                       0.530740 -0.1543930 0.8823620        0.9092040
      12                       0.602614  1.7854800 0.1244280        0.4977140
         degrees_of_freedom
      1                  17
      2                  17
      3                  17
      4                  17
      5                   6
      6                   6
      7                   6
      8                   6
      9                   6
      10                  6
      11                  6
      12                  6

