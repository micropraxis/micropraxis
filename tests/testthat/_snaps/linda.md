# output format / without random effects / formats a single fixed-effect coefficient

    Code
      y
    Output
      $variables
      [1] "day"
      
      $bias
             day 
      0.05326569 
      
      $output
      $output$day
                BaseMean LogFoldChange LogFoldChangeStandardError    Statistic
      feature_1 296050.8 -0.0533316176                  0.1752703 -0.304282165
      feature_2 258546.8  0.0005382385                  0.1708831  0.003149746
      feature_3 221654.7  0.0656436770                  0.1949349  0.336746612
      feature_4 223747.7 -0.2259130670                  0.1759546 -1.283928210
                   PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.7634314      0.9975119               25
      feature_2 0.9975119      0.9975119               25
      feature_3 0.7391185      0.9975119               25
      feature_4 0.2109395      0.8437580               25
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      $provenance
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = "~ day") 
      
      attr(,"class")
      [1] "micropraxis_linda" "micropraxis"      

# output format / without random effects / formats multiple coefficients from one categorical predictor

    Code
      y
    Output
      $variables
      [1] "doseLow"    "doseMedium"
      
      $bias
         doseLow doseMedium 
      -0.6621714 -0.2757554 
      
      $output
      $output$doseLow
                BaseMean LogFoldChange LogFoldChangeStandardError  Statistic
      feature_1 253089.8    1.32234519                  0.3943133  3.3535392
      feature_2 323976.8   -0.12973104                  0.3873194 -0.3349459
      feature_3 274497.3   -0.04377717                  0.4597162 -0.0952265
      feature_4 148436.1    1.49984867                  0.3952109  3.7950587
                      PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.0026423161    0.005284632               24
      feature_2 0.7405758028    0.924925565               24
      feature_3 0.9249255646    0.924925565               24
      feature_4 0.0008829262    0.003531705               24
      
      $output$doseMedium
                BaseMean LogFoldChange LogFoldChangeStandardError  Statistic
      feature_1 253089.8    0.15595566                  0.3943133  0.3955120
      feature_2 323976.8   -0.04694974                  0.3873194 -0.1212171
      feature_3 274497.3   -0.08194254                  0.4597162 -0.1782459
      feature_4 148436.1    1.07595840                  0.3952109  2.7224916
                    PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.69595886     0.90452827               24
      feature_2 0.90452827     0.90452827               24
      feature_3 0.86002588     0.90452827               24
      feature_4 0.01187718     0.04750871               24
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      $provenance
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = "~ dose") 
      
      attr(,"class")
      [1] "micropraxis_linda" "micropraxis"      

# output format / without random effects / formats coefficients from multiple fixed-effect predictors

    Code
      y
    Output
      $variables
      [1] "day"        "doseLow"    "doseMedium"
      
      $bias
              day     doseLow  doseMedium 
       0.05326569 -0.66217141 -0.27575545 
      
      $output
      $output$day
                BaseMean LogFoldChange LogFoldChangeStandardError    Statistic
      feature_1 253089.8 -0.0533316176                  0.1675725 -0.318259971
      feature_2 323976.8  0.0005382385                  0.1642175  0.003277595
      feature_3 274497.3  0.0656436770                  0.1937872  0.338740978
      feature_4 148436.1 -0.2259130670                  0.1640505 -1.377094620
                   PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.7531596      0.9974131               23
      feature_2 0.9974131      0.9974131               23
      feature_3 0.7378779      0.9974131               23
      feature_4 0.1817392      0.7269570               23
      
      $output$doseLow
                BaseMean LogFoldChange LogFoldChangeStandardError   Statistic
      feature_1 253089.8    1.32234519                  0.4027942  3.28293048
      feature_2 323976.8   -0.12973104                  0.3947298 -0.32865788
      feature_3 274497.3   -0.04377717                  0.4658065 -0.09398144
      feature_4 148436.1    1.49984867                  0.3943283  3.80355284
                      PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.0032614338    0.006522868               23
      feature_2 0.7453879708    0.925937835               23
      feature_3 0.9259378352    0.925937835               23
      feature_4 0.0009151392    0.003660557               23
      
      $output$doseMedium
                BaseMean LogFoldChange LogFoldChangeStandardError  Statistic
      feature_1 253089.8    0.15595566                  0.4027942  0.3871845
      feature_2 323976.8   -0.04694974                  0.3947298 -0.1189415
      feature_3 274497.3   -0.08194254                  0.4658065 -0.1759154
      feature_4 148436.1    1.07595840                  0.3943283  2.7285850
                    PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.70217916     0.90635449               23
      feature_2 0.90635449     0.90635449               23
      feature_3 0.86190009     0.90635449               23
      feature_4 0.01197494     0.04789975               23
      
      
      $fit_diagnostics
      $fit_diagnostics$model_type
      [1] "linear fixed-effects model"
      
      $fit_diagnostics$feature_count
      [1] 4
      
      
      $provenance
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = "~ day + dose") 
      
      attr(,"class")
      [1] "micropraxis_linda" "micropraxis"      

# output format / with random effects / formats mixed-model results consistently with fixed-effect results

    Code
      y
    Output
      $variables
      [1] "day"        "doseLow"    "doseMedium"
      
      $bias
              day     doseLow  doseMedium 
       0.05326569 -0.66217141 -0.27575545 
      
      $output
      $output$day
                BaseMean LogFoldChange LogFoldChangeStandardError    Statistic
      feature_1 253089.8 -0.0533316176                  0.1675725 -0.318259972
      feature_2 323976.8  0.0005382385                  0.1642175  0.003277595
      feature_3 274497.3  0.0656436770                  0.1833049  0.358112004
      feature_4 148436.1 -0.2259130670                  0.1192816 -1.893946573
                    PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.75416422      0.9974230               17
      feature_2 0.99742302      0.9974230               17
      feature_3 0.72466752      0.9974230               17
      feature_4 0.07537706      0.3015082               17
      
      $output$doseLow
                BaseMean LogFoldChange LogFoldChangeStandardError   Statistic
      feature_1 253089.8    1.32234519                  0.4027942  3.28293045
      feature_2 323976.8   -0.12973104                  0.3947298 -0.32865788
      feature_3 274497.3   -0.04377717                  0.5307398 -0.08248329
      feature_4 148436.1    1.49984867                  0.6026144  2.48890289
                    PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.01676110     0.06704442                6
      feature_2 0.75358215     0.93694528                6
      feature_3 0.93694528     0.93694528                6
      feature_4 0.04723233     0.09446467                6
      
      $output$doseMedium
                BaseMean LogFoldChange LogFoldChangeStandardError  Statistic
      feature_1 253089.8    0.15595566                  0.4027942  0.3871845
      feature_2 323976.8   -0.04694974                  0.3947298 -0.1189415
      feature_3 274497.3   -0.08194254                  0.5307398 -0.1543930
      feature_4 148436.1    1.07595840                  0.6026144  1.7854841
                   PValue AdjustedPValue DegreesOfFreedom
      feature_1 0.7119807      0.9092041                6
      feature_2 0.9092041      0.9092041                6
      feature_3 0.8823623      0.9092041                6
      feature_4 0.1244284      0.4977136                6
      
      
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
      
      
      $provenance
      micropraxis(counts = matrix(runif(1, 100, n = nsamples * nfeatures), nrow = nsamples, ncol = nfeatures, dimnames = list(paste0("sample_", seq_len(nsamples)), paste0("feature_", seq_len(nfeatures)))), sample_data = data.frame(day = rep(c(0, 7, 14), each = 9), dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3), subject = rep(paste0("Subj_", seq_len(9)), times = 3), row.names = paste0("sample_", seq_len(27)))) |>
        clr(base = 2) |>
        linda(fixed_effects = "~ day + dose", random_effects = "~ 1 | subject") 
      
      attr(,"class")
      [1] "micropraxis_linda" "micropraxis"      

# output format / as.data.frame / outputs tidy data frame, e.g., for ggplot2

    Code
      as.data.frame(y)
    Output
           Feature   Variable BaseMean LogFoldChange LogFoldChangeStandardError
      1  feature_1        day 253089.8 -0.0533316176                  0.1675725
      2  feature_2        day 323976.8  0.0005382385                  0.1642175
      3  feature_3        day 274497.3  0.0656436770                  0.1833049
      4  feature_4        day 148436.1 -0.2259130670                  0.1192816
      5  feature_1    doseLow 253089.8  1.3223451939                  0.4027942
      6  feature_2    doseLow 323976.8 -0.1297310448                  0.3947298
      7  feature_3    doseLow 274497.3 -0.0437771675                  0.5307398
      8  feature_4    doseLow 148436.1  1.4998486674                  0.6026144
      9  feature_1 doseMedium 253089.8  0.1559556570                  0.4027942
      10 feature_2 doseMedium 323976.8 -0.0469497360                  0.3947298
      11 feature_3 doseMedium 274497.3 -0.0819425380                  0.5307398
      12 feature_4 doseMedium 148436.1  1.0759583977                  0.6026144
            Statistic     PValue AdjustedPValue DegreesOfFreedom
      1  -0.318259972 0.75416422     0.99742302               17
      2   0.003277595 0.99742302     0.99742302               17
      3   0.358112004 0.72466752     0.99742302               17
      4  -1.893946573 0.07537706     0.30150824               17
      5   3.282930447 0.01676110     0.06704442                6
      6  -0.328657879 0.75358215     0.93694528                6
      7  -0.082483292 0.93694528     0.93694528                6
      8   2.488902886 0.04723233     0.09446467                6
      9   0.387184509 0.71198067     0.90920406                6
      10 -0.118941466 0.90920406     0.90920406                6
      11 -0.154393047 0.88236230     0.90920406                6
      12  1.785484109 0.12442841     0.49771364                6

