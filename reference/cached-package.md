# cached: Cache Slow Steps Until Their Code or Data Change

Runs a block of code once and saves its value to a file. Later calls
load the value instead, until something the code depends on changes: the
code itself, the variables it uses, the functions it calls (and their S3
and S4 methods), the versions of the packages it uses, the random number
settings or the R version. Dependencies are found by reading the code,
as in the 'targets' package, so a fresh R session or a notebook cell
does not rerun a slow analysis.

## See also

Useful links:

- <https://github.com/dm-k1/cached>

- <https://dm-k1.github.io/cached/>

- Report bugs at <https://github.com/dm-k1/cached/issues>

## Author

**Maintainer**: D.M. Kloppenburg
<192165061+dm-k1@users.noreply.github.com>

Authors:

- D.M. Kloppenburg <192165061+dm-k1@users.noreply.github.com>
