# Optional patches

These patches change behavior on purpose and are not part of hmslite. They apply
to the sources of the version they are shipped with, one of them or both, in any
order:

```sh
git am inst/patches/hms-pr-231.patch
git am inst/patches/keep-class.patch
```

- `hms-pr-231.patch` follows <https://github.com/tidyverse/hms/pull/231>, which
  is not merged. `seq()` works without `to`, `hms()` rejects input of length zero
  that is not numeric, and `as.character()` returns `character()` for an empty
  vector.
- `keep-class.patch` keeps the class `hms` in `+`, `-`, `*` and `/`, where hms
  returns a plain `difftime`. It has no effect before R 4.3.0. Older versions
  cannot choose between two different methods for an operator: they warn and use
  neither, and adding a time to a `Date` would then add seconds as days.

With either patch the results differ from the released hms, so `tools/fuzz.R`
reports differences.
