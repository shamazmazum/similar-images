# similar-images
![CI](https://github.com/shamazmazum/similar-images/workflows/CI/badge.svg)

**similar-images** is a small library which can find similar images in
big datasets. Simply call `find-similar` function with the directory
which contains your images as its single argument:

``` lisp
(find-similar "/path/to/my/pictures")
```

This will scan the directory and its subdirectories for images and
return sets of similar images (if any) in a list. There are some
keyword arguments, the most important of them is `threshold` which is
a small integer value. The bigger this value is the more different
images are considered similar. When this value exceeds `64` (perceptual hash
length) all the images are considered similar. The default value is good enough
to find images with just tiny differences.

**Good news:** Since 12-05-2020 there is a new `find-similar-prob`
function which does all the same as `find-similar` but much much
faster!

Another good function is `similar-subset` which allows to compare a
small set of images with a bigger one and find images in the small set
which have similar pictures in the big one. Usage:

``` lisp
(similar-subset "/path/to/small/set" "/path/to/bigger/set")
```

It has the same keyword arguments as `find-similar`.

## Principle of work

When you call `find-similar` the directory is scanned for images. For all found
images a 64-bit perceptual hash is calculated (aHash, dHash or pHash at your
choice, more info
[here](http://www.hackerfactor.com/blog/?/archives/432-Looks-Like-It.html)).
Two perceptual hashes are "close" to each other when two corresponding images
are similar. The measure of "proximity" of hashes is called Hamming
distance. Because a hash is 64-bit, the distance function can be in range from 0
(two pictures are almost identical) to 64 (two pictures are very
distinct). Hence, we have 64-dimensional space of hashes and need to find hashes
which are close enough. Here vantage point trees come to help us which are
designed exactly for that purpose. The tree is constructed on a set of hashes
with `O(n log n)` time complexity where `n` is a number of hashes in the
set. Then for each element in the set close elements are found (search operation
is `O(log n)`) which again gives us `O(n log n)`. This is much faster than a
naïve `O(n^2)` search. Also all computed hashes are backed to SQLite database
(`hashes.db` in your directory) so only hashes to the new files are calculated.

`find-similar-prob` is a stohastic `O(n^2)` algorithm with just a tiny constant
which is based on random projections.

## CLI tool

CLI tool can be used to review found similar images. It is written with GTK4
toolkit.

Control keys:
* `Right arrow` — expand match
* `Left arrow` — collapse match
* `Delete` — delete an image


### Usage

~~~~
Usage: similar-images [-q|--quiet]
                      prune DIRECTORY |
                      find
                      [-r|--recursive] [--no-db] [--threads N]
                      [-t|--threshold T] [-h|--hash HASH] [-e|--exhaustive]
                      [--remove-errored] [--big-set BIG-DIRECTORY]
                      [--ignore-types TYPES] [-m|--mode MODE]
                      DIRECTORY

Description of commands
find      Find similar images in a directory
prune     Remove old entries from the database

Description of flags and options
-m|--mode MODE              Mode of operation (view or print)
--ignore-types TYPES        List of image types to be ignored, separated by comma
--big-set BIG-DIRECTORY     Specify the big set to match against
--remove-errored            Remove images which cannot be read (dangerous!)
-e|--exhaustive             Run exhaustive search (slow)
-h|--hash HASH              Hash function to use (can be ahash, dhash or phash)
-t|--threshold T            Sensitivity of the algorithm (0-64). Lesser values mean lower sensibility. Good values to try are (4-8).
--threads N                 Number of threads for hash calculation
--no-db                     Do not use the database
-r|--recursive              Search for images recursively
-q|--quiet                  Be quiet
~~~~

Subcommand `find` does the search. There are 2 modes of operation of this
subcommand. The first one is used when you do not specify `--big-set` option. In
this mode images in `DIRECTORY` are searched for similarities. If you provide
`--big-set` option then images in `DIRECTORY` are compared not with each other
but with images from `BIG-DIRECTORY` (useful when you want to check if you
already have a few pictures in your collection).

Also there are additional 3 modes based on what you want to do with the
results. `view` is a mode used by default which launches simple GTK4 viewer with
found images separated into groups by similarity. `print` just prints found
images to console.

You may wish to use `-r` to scan all sub directories of `DIRECTORY` or
`BIG-DIRECTORY`. `--remove-errored` removes all images which cannot be
read. `--threads` sets the number of threads which calculate image hashes.

Subcommand `prune` can be used to remove entries in the hash database which are
related to non-existing files.

### Examples

To find and demonstrate similar images in a directory `photos` and all its
subdirectories using dhash and a similarity threshold of `6` use

~~~~
similar-images find -r --threads 4 -t 6 -h dhash -m view photos
~~~~

Missing hashes will be calculated using 4 threads.

## Installation

You can install **similar-images** with qlot:

~~~~
qlot install
~~~~

CLI tool can be build like so:

~~~~
qlot exec sbcl --dynamic-space-size 32gb
(asdf:make :similar-images/cli)
~~~~

**similar-images** loads all image hashes into memory, so make sure you have a
big heap for that. If you are using `sbcl` load it supplying
`--dynamic-space-size XXgb` option where `XX` is a big number before building
CLI tool.


## Caveats

PNG loader `pngload` sometimes fails to load semi-broken png images which can be
loaded with another libraries, so `--remove-errored` option must be used with
care.

Do not forget to specify big dynamic space size (Despite that **similar-images**
will use only 1-2 Gb the bigger dynamic space you use the better).

Currently the hash database stores only file names and hashes. So if you change
that image later the hash will be the same as before changing.

## Dependencies

* GTK4 (for viewer)
* jpeg-turbo C library (via `jpeg-turbo`)
* libheif
* SQLite

## TODO

* Timestamps for database entries.
