# tarp 0.3.0

The first version prepared for CRAN.

* New `tarp()`: checks a table, flags its data errors and proposes repairs in one
  call. Its result has `print()`, `summary()` and `plot()` methods.
* New `tarp_clean()`: the table with the repairs in place, all of them or those chosen.
* New `tarp_what_if()`: the verdict if a value were another one.
* New `tarp_safe_export()`: makes a table safe to open in a spreadsheet.
* `tarp_explain()`, `tarp_methods_text()` and `tarp_settings_json()` also take the
  result of `tarp()`.
* Every help page has an example, and there is a tutorial: `vignette("tarp")`.
* The package has no real data: `tarp_panel_sdg()`, `tarp_sample_table()` and
  `tarp_example_path()` are gone. Use `tarp_simulate()` or `tarp_benchmark()`.
* `citation("tarp")` says how to cite the package.
* The user's random numbers are left as they were.
* The package works on systems whose language settings do not use UTF-8.
* The cleaned table no longer rounds your numbers to 7 digits.
* `tarp_benchmark()` is no longer disturbed by objects of the same name in the
  user's workspace.

# tarp 0.2.0

* A country is compared with its geographic neighbours, as in the paper, when they are
  known: for the 54 African countries and for the simulated benchmark. Other tables use
  their regions. `peers = "region"` gives the results of version 0.1.0.

# tarp 0.1.0

* First version, the engine of the TARP web application.
