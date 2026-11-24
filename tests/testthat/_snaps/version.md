# check_object_version() / when the object is from an older major / says to rebuild it or reinstall the older major

    Code
      check_object_version(x)
    Condition
      Error:
      ! This object was created by micropraxis 1.x, but micropraxis 2.3.0 is installed. Objects can't be used across major versions.
      * To rebuild it, rerun the code that created it with micropraxis 2.3.0.
      * To see the steps that created it, use `read_provenance()`.
      * To keep using it, install the latest micropraxis 1.x.

# check_object_version() / when the object is from a newer major / says to rebuild it or update micropraxis

    Code
      check_object_version(x)
    Condition
      Error:
      ! This object was created by micropraxis 3.x, but micropraxis 2.3.0 is installed. Objects can't be used across major versions.
      * To rebuild it, rerun the code that created it with micropraxis 2.3.0.
      * To see the steps that created it, use `read_provenance()`.
      * To keep using it, update micropraxis to the latest 3.x.

