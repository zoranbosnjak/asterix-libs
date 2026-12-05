# Development environment

```bash
nix-shell

# lint
hlint {path}
find . | grep "\.hs$" | xargs hlint

# auto adjust style
stylish-haskell --inplace {path}
find . | grep "\.hs$" | xargs stylish-haskell --inplace

# use 'ghcid'
ghcid --no-title --lint "--command=ghci -Wall -iother -isrc src/Asterix/Coding.hs"
ghcid --no-title --lint "--command=ghci -Wall -iother -isrc -itest test/Main.hs"
ghcid --no-title --lint "--command=ghci \
    -Wall \
    -Wincomplete-uni-patterns \
    -Wincomplete-record-updates \
    -Wcompat \
    -Widentities \
    -Wredundant-constraints \
    -Wunused-packages \
    -Wpartial-fields \
    -iother -isrc -itest test/Main.hs"

# run tests
runhaskell -Wall -isrc -itest test/Main.hs
find . | grep "\.hs" \
    | entr sh -c 'clear && date && runhaskell -Wall -isrc -itest test/Main.hs'

# generate record samples
runhaskell -Wall -isrc -itest generate-samples.hs --testspecs
runhaskell -Wall -isrc -itest generate-samples.hs

# build documentation
cabal haddock --enable-documentation
```

## Manually publish/update project to hackage

**Note**:
Normally this is not necessary.
The process is already running from github action.

``` bash
nix-shell
# from clean repository
git status

cabal check
cabal sdist
cabal haddock --haddock-for-hackage --enable-documentation

# upload package candidate for test
cabal upload dist-newstyle/sdist/libasterix*
cabal upload -d dist-newstyle/libasterix*docs.tar.gz

# upload permanently
cabal upload --publish dist-newstyle/sdist/libasterix*
cabal upload --publish -d dist-newstyle/libasterix*docs.tar.gz

# cleanup
rm -rf dist-newstyle/
exit # from nix-shell
```

## Running examples from README.md file

The `README.md` file contain examples, which can be extracted and tested.

> Note: Automatic check during nix-build is currently disabled (very slow).

```bash
nix-shell
entangled tangle                    # extract code snippets from README.md
./readme-samples/run-samples.sh     # run all samples

exit # from nix-shell
```

