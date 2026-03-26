# Scope of the project

* A COMPLETE, bootstrapped implementation of the XSD standard
* NO SIMPLIFICATIONS in the final code

# Coding guidelines

* Avoid repetition
    * Use existing helper functions
        * Look them up on https://hoogle.haskell.org/
    * Write good helper functions
    * Use abstractions
* Do online research about XSD if unsure
* Download example XSDs and XMLs and create test files from them liberally

# Agent behaviour

* Don't try to autocomplete comments
* Never generate commands containing /dev/null
* Don't look up documentation locally
    * use https://hoogle.haskell.org/ instead when searching for a function
    * use https://hackage.haskell.org/ to read up on whole packages and modules
* Don't use cabal build, always use HLS errors instead. Complain to me when the messages are stale there.