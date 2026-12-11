# Kiwi wishlist

This is what I would like for Kiwi. Help welcome :


## Packaging

Make packages for Linux, MacOS, MSWindows

Make a nix-based build process so that people can build fast if they
already have most dependencies.


## Prepare for off-memory

At the moment, Kiwi keeps everything in memory : pages, index, and
search-engine. This behaviour is reasonable for most databases on most
hardware, however if people start to have databases with more than
100MB of raw pages content and thousands of pages, it may eat too much
memory.

Off-loading page content is easy.

Off-loading meta data index is hard and non-desirable since it takes
negligible memory and should remain super-fast for user-experience.

Off-loading search-engine would require to switch to an other
solution, like Xapian, sqlite etc. This is definitely doable, and can
be kept as an alternative to in-memory search-engine.


