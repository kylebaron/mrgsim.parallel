# mrgsim.parallel (development version)

- Add support for writing output in `qs2` format; support for the `qs` 
  format has been removed.

- The file stream and locker tools are no longer exported; use the 
  [paquet](https://github.com/metrumresearchgroup/paquet) package instead. 
  These tools were developed in paquet and are duplicated here; paquet is now 
  the home for them, and they will be removed from mrgsim.parallel in a 
  future release once paquet is available on CRAN. The functions are still 
  present internally so that `bg_mrgsim_d()` works as before, but they are 
  no longer documented or supported for direct use. The following 
  functions are affected:
  
  - Streams: `new_stream()`, `file_stream()`, `file_set()`, `format_stream()`,
    `ext_stream()`, `locate_stream()`, `format_is_set()`, `is.stream_format()`,
    `is.file_stream()`, `is.file_set_item()`, `is.locker_stream()` 
  - Writing: `write_stream()` and its methods
  - Lockers: `setup_locker()`, `reset_locker()`, `version_locker()`, 
    `is_locker_dir()`
  - Reading `fst` files: `internalize_fst()`, `get_fst()`, `list_fst()`, 
    `head_fst()`
  - Chunking data frames: `chunk_by_id()`, `chunk_by_cols()`, `chunk_by_row()`
  - Other: `temp_ds()`
  
  Simulation functions (e.g. `future_mrgsim_d()`, `mc_mrgsim_d()`, 
  `bg_mrgsim_d()`) still chunk data frames via `nchunk` and still accept a 
  list of data frames as `data`. To read back `fst` files saved by 
  `bg_mrgsim_d()`, use `fst::read_fst()` on `list.files(<locker>, full.names = 
  TRUE)` and bind the results (e.g. with `dplyr::bind_rows()`), or use 
  `paquet::internalize_fst()`.
  
  Be aware that the paquet and mrgsim.parallel versions have diverged: 
  paquet marks locker directories with `.paquet-locker-dir` (here it is 
  `.mrgsim-parallel-locker-dir`), paquet names the `qs2` stream format 
  `qdata` and writes it with `qs2::qd_save()` (here it is `qs2::qs_save()`), 
  `paquet::internalize_fst()` returns a list rather than a data frame, and 
  paquet uses `config_locker()` rather than `noreset_locker()`. Lockers and 
  files created with one package may not be recognized by the other.

- Deprecate the `.locker` and `.tag` arguments to `bg_mrgsim_d()`; a 
  deprecation warning is issued when either is used. The arguments still work 
  for now, but will be removed in a future release; see paquet for tools 
  to manage file output. Documentation and vignette content about locker 
  directories has been removed.

- Deprecate `noreset_locker()` (still exported, with no paquet equivalent); 
  a deprecation warning is issued when it is called.

# mrgsim.parallel 0.3.0

- Fix anchor links to functions in other packages (#25). 

- Fixed bug in `tag` argument to `bg_mrgsim_d()`; simulations are now
  properly stored in `.locker/.tag` (#23). 

- Add support for saving background sims in parquet format (#22).

- Add method to create a new stream from a data frame (#20).


# mrgsim.parallel 0.2.0

- Add `bg_mrgsim_d()` to simulate data sets in background R processes (#16)

- Add `new_stream()` to create file stream objects (#16)

- Add tools for manipulating file stream objects: `locate_stream()`, 
  `format_stream()`, `ext_stream()` (#16)
  
- Add `file_set()` as a lower-level function for creating file sets (#16)

- Add `write_stream()` generic and methods for writing `fst`, `feather`, `qs`,
  `rds` file formats (#16)
  
- Add utilities for managing locker storage space: `setup_locker()`, 
  `reset_locker()`, `noreset_locker()`, `version_locker()` (#16)

- Add some utility functions for working with outputs written in `fst` format:
  `internalize_fst()`, `head_fst()`, `list_fst()` (#16)
