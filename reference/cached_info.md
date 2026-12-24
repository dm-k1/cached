# What a cache file was computed with

`cached_info()` reads a file saved by
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md) without
running anything: when the value was computed, how long that took, which
parts its key holds, and the session it was computed in
([`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html): R version,
platform, BLAS and LAPACK, and the versions of the loaded packages). Use
it to see which setup produced a saved result, for example when a number
differs between two runs of an analysis.

The session is a record only: it is not part of the key, so updating a
package the code does not use does not rerun the step.

## Usage

``` r
cached_info(name, dir = getOption("cached.dir", "cache"))
```

## Arguments

- name:

  Name of the step, as given to
  [`cached()`](https://dm-k1.github.io/cached/reference/cached.md).

- dir:

  Folder for the cache files. Defaults to the `cached.dir` option, or
  `"cache"`.

## Value

A list with `name`, `file`, `computed` (the start time), `duration`,
`parts` (the names of the parts of the key) and `session` (a
`sessionInfo` object; `NULL` for files saved before version 0.1.0).

## See also

Other caching:
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md)

## Examples

``` r
dir <- file.path(tempdir(), "cached-info-example")
x <- 1:10
cached("mean_x", mean(x), dir = dir)
#> mean_x: computed (took 0 secs).
#> [1] 5.5
info <- cached_info("mean_x", dir = dir)
info$computed
#> [1] "2026-12-24 16:10:36 UTC"
info$parts
#> [1] "the code"            "settings"            "random number state"
#> [4] "package base"        "x"                   "extra"              
info$session
#> R version 4.6.2 (2026-10-29)
#> Platform: x86_64-pc-linux-gnu
#> Running under: Ubuntu 26.04.1 LTS
#> 
#> Matrix products: default
#> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
#> 
#> locale:
#>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
#>  [4] LC_COLLATE=C           LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
#>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
#> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
#> 
#> time zone: UTC
#> tzcode source: system (glibc)
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] cached_0.1.0.9000
#> 
#> loaded via a namespace (and not attached):
#>  [1] jsonlite_2.1.0    compiler_4.6.2    xml2_1.6.0        jquerylib_0.1.4  
#>  [5] textshaping_1.1.0 systemfonts_1.3.6 yaml_2.3.12       fastmap_1.2.0    
#>  [9] R6_2.6.1          curl_8.3.0        httr2_1.3.0       knitr_1.53       
#> [13] tibble_3.3.1      desc_1.4.3        openssl_3.0.0     bslib_0.12.0     
#> [17] pillar_1.11.1     rlang_1.3.0       cachem_1.1.0      xfun_0.64        
#> [21] fs_2.1.0          sass_0.5.0        otel_0.3.0        memoise_2.0.1    
#> [25] cli_3.6.6         pkgdown_2.2.1     withr_3.0.3       magrittr_2.0.5   
#> [29] digest_0.6.39     fontawesome_0.5.3 askpass_1.2.1     lifecycle_1.0.5  
#> [33] vctrs_0.7.4       downlit_0.4.5     evaluate_1.0.5    glue_1.8.1       
#> [37] whisker_0.4.1     codetools_0.2-20  ragg_1.6.0        fansi_1.0.7      
#> [41] rmarkdown_2.33    purrr_1.3.0       tools_4.6.2       pkgconfig_2.0.3  
#> [45] htmltools_0.5.9  

unlink(dir, recursive = TRUE)
```
