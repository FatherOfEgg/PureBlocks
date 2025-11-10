default:
    fourmolu -i app src
    cabal build
    cabal run PureBlocks-exe

clean:
    cabal clean

tree:
    tree -I dist-newstyle