# Scope of the project

* A COMPLETE, bootstrapped implementation of the XSD standard
* NO SIMPLIFICATIONS in the final code

# About this repo

* We don't use git here, instead jujutsu (jj): https://docs.jj-vcs.dev/latest/tutorial/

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
* Never generate commands containing /dev/null!
  For example, don't: `somecommand 2>/dev/null`
  Instead just: `somecommand`
* Don't create files in /tmp when making experiments.
  Rather add new test cases to the suite,
  or use `jj` to create a new revision where you can experiment and then abandon.
* Don't look up documentation locally
    * use https://hoogle.haskell.org/ instead when searching for a function
    * use https://hackage.haskell.org/ to read up on whole packages and modules

# Your coding loop

In order to get the test suite completely green,
fix the test errors with this cycle:

1. Run `cabal run xsd-golden-to-hs` to recreate all the Haskell files
2. Look at some test errors
3. Do `jj new` and `jj describe -m "some commit msg"` to create a new revision (we use jujutsu instead of git in this repo)
4. Fix the bugs by modifying BootstrapSchema and GenerateBootstrap
5. Repeat from 1. until no test errors are left

## Key points for development

* Do never touch the generated files directly!
* Adapt Generate1 and Generate2 only if absolutely necessary.
