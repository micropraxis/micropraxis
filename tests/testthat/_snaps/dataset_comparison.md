# dataset_comparison / print / summarizes the change overall and by group

    Code
      print(dataset_comparison(x, filtered, group_by = "group"))
    Output
      A micropraxis dataset comparison:
         samples: 4 -> 3
        features: 4 -> 2
           reads: 14 -> 11
      
      By group:
        samples reads  observed features lost features
      a 2 -> 1  7 -> 4 3 -> 1            2 (66.7%)    
      z 2 -> 2  7 -> 7 2 -> 2            0 ( 0.0%)    

# dataset_comparison / print / summarizes only the overall change without group_by

    Code
      print(dataset_comparison(x, filtered))
    Output
      A micropraxis dataset comparison:
         samples: 4 -> 3
        features: 4 -> 2
           reads: 14 -> 11

