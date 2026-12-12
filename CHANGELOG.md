# Changelog

## v0.4 -> v0.5

* Improvement: Imago was updated so it now understands HEIF pictures (libheif is
  a new dependency for similar-images).
* Improvement: SDL2 viewer is replaced with GTK4 viewer (without a memory leak,
  surprisingly). All images are opened with gdk-pixbuf.
* Improvement: A new hash called pHash is added. It's the most robust but
  somewhat slow. Requires fftw3 for single precision floats. Now it's the
  default hash function.
* Improvement: Less identical results are returned by search functions.
* Incompatible change: `remove` operation mode was removed (too fragile).
* Incompatible change: All hashes are now only 64-bit (instead of 1024-bit). The
  database will be rebuilt as you run this version for the first time.

## v0.3 -> v0.4

* Remove GTK viewer completely
* SDL viewer now has more informational and concise labels
* CLI tool now has subcommands `find` for searching and `prune` for pruning
  stale entries from a database.
* Add exhaustive search option.

## v0.2 -> v0.3

* Leaky GTK viewer is replaced by somewhat more simple SDL2 viewer by default
  (an old viewer is still accessible in `similar-images/viewer` system). Keys in
  the new viewer: `esc` for exit, `delete` for deleting a file, arrows for
  navigation.
