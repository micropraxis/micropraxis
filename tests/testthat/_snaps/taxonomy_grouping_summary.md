# taxonomy_grouping_summary / print / summarizes the grouping overall and by group

    Code
      print(taxonomy_grouping_summary(taxonomy_test_dataset(), level = "genus",
      group_by = "group"))
    Output
      A micropraxis taxonomy grouping summary at level "genus":
                   features: 4 -> 3
        unassigned features: 3 -> 2
           unassigned reads: 8 of 14 (57.1%)
      
      By group:
        samples observed features unassigned reads
      a 2       3 -> 2            7 of 7 (100.0%) 
      z 2       2 -> 2            1 of 7 ( 14.3%) 

# taxonomy_grouping_summary / print / summarizes only the overall grouping without group_by

    Code
      print(taxonomy_grouping_summary(taxonomy_test_dataset(), level = "genus"))
    Output
      A micropraxis taxonomy grouping summary at level "genus":
                   features: 4 -> 3
        unassigned features: 3 -> 2
           unassigned reads: 8 of 14 (57.1%)

