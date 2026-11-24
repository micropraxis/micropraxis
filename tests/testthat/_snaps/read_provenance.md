# read_provenance() / when the object is from another major with a known layout / returns its steps and warns that they were read as best effort

    Code
      result <- read_provenance(x)
    Condition
      Warning:
      This object was created by micropraxis 1.x, but micropraxis 2.0.0 is installed. Its provenance was read on a best-effort basis. Rerunning these steps with micropraxis 2.0.0 may give different results.

# read_provenance() / when the object is from a major without a known layout / returns its steps as a best guess and warns that it is a guess

    Code
      result <- read_provenance(x)
    Condition
      Warning:
      This object was created by micropraxis 3.x, but micropraxis 1.2.0 is installed. micropraxis 1.2.0 doesn't know how micropraxis 3.x stores provenance, so this is a best guess and may be incomplete or wrong. Rerunning these steps with micropraxis 1.2.0 may give different results.

