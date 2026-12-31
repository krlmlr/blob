# Construct a blob object

`new_blob()` is a low-level constructor that takes a list of raw
vectors. `blob()` constructs a blob from individual raw vectors.
`as_blob()` and `is_blob()` are simple forwarders to
[`vctrs::vec_cast()`](https://vctrs.r-lib.org/reference/vec_cast.html)
and [`inherits()`](https://rdrr.io/r/base/class.html), respectively.

## Usage

``` r
blob(...)

new_blob(x = list())

validate_blob(x)

as_blob(x)

is_blob(x)
```

## Arguments

- ...:

  Individual raw vectors

- x:

  A list of raw vectors, or other object to coerce

## Value

`blob()` and `new_blob()` return a blob. `as_blob()` returns a blob, or
`NULL` if `x` is `NULL`, and raises an error if `x` cannot be converted.
`validate_blob()` returns `NULL` invisibly, or raises an error if `x` is
not a list of raw vectors. `is_blob()` returns `TRUE` or `FALSE`.

## Missing values

A missing element of a blob is represented by `NULL`, and
[`is.na()`](https://rdrr.io/r/base/NA.html) detects it. `c(x, NA)`,
`as_blob(NA)` and `as_blob(NA_character_)` create a missing element.

To make an existing element missing, use one of:

- `x[i] <- list(NULL)`,

- `x[i] <- blob(NULL)`,

- `is.na(x) <- i`,

- `x <- vctrs::vec_assign(x, i, NA)`, see
  [`vctrs::vec_assign()`](https://vctrs.r-lib.org/reference/vec_slice.html).

The first two forms work with `[<-` only, `x[[i]] <- list(NULL)` and
`x$name <- list(NULL)` raise an error.

Assigning a logical `NA` with `[<-`, `[[<-` or `$<-` does *not* make an
element missing. `x[i] <- NA`, `x[[i]] <- NA` and `x$name <- NA`
currently store a single zero byte instead, for which
[`is.na()`](https://rdrr.io/r/base/NA.html) is `FALSE`. Blobs inherit
these assignment methods from
[`vctrs::list_of()`](https://vctrs.r-lib.org/reference/list_of.html),
and this result with them: it is how `list_of` works today, not a
guarantee that blob makes. The methods cast the value to a raw vector,
and a raw vector has no missing value, so that `NA` becomes `as.raw(0)`.
A missing value of another type, such as `NA_integer_` or
`NA_character_`, raises an error in these assignments.
[`replace()`](https://rdrr.io/r/base/replace.html) and `df$x[i] <- NA`
for a blob column `x` of a data frame assign with `[<-` and store a zero
byte, too. Not all code does: for a tibble, `tb[i, "x"] <- NA` gives a
missing element.

With vctrs 0.7.0 or later, assigning a literal `NULL` with `[<-`, `[[<-`
or `$<-` removes the elements and shortens the blob, as for a list.

## See also

[`as.blob()`](https://blob.tidyverse.org/reference/as.blob.md) for the
legacy interface for specifying casts.

## Examples

``` r
x1 <- charToRaw("Good morning")
x2 <- as.raw(c(0x48, 0x65, 0x6c, 0x6c, 0x6f))

new_blob(list(x1, x2))
#> <blob[2]>
#> [1] blob[12 B] blob[5 B] 
blob(x1, x2)
#> <blob[2]>
#> [1] blob[12 B] blob[5 B] 

as.blob(c("Good morning", "Good evening"))
#> Warning: as.blob() is deprecated, use as_blob().
#> This warning is displayed once per session.
#> <blob[2]>
#> [1] blob[12 B] blob[12 B]

# A missing element is `NULL`, assign it with `list(NULL)` or `is.na<-`
x <- blob(x1, x2)
x[2] <- list(NULL)
x
#> <blob[2]>
#> [1] blob[12 B] <NA>      
is.na(x)
#> [1] FALSE  TRUE

x <- blob(x1, x2)
is.na(x) <- 2
is.na(x)
#> [1] FALSE  TRUE

# Assigning a logical `NA` stores a zero byte, not a missing element
x <- blob(x1, x2)
x[1] <- NA
x[[1]]
#> [1] 00
is.na(x)
#> [1] FALSE FALSE
```
