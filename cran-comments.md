## Test environments
* local Windows 11, R 4.4.1
* local check with devtools::check()

## R CMD check results
There were no ERRORs or WARNINGs.

There were 3 NOTEs:

* checking package dependencies ... NOTE
  Package suggested but not available for checking: 'duckdb'
  
  This is an optional Suggests dependency used only for the experimental
  DuckDB backend. The package works fully without it (SQLite is the default).

* checking for future file timestamps ... NOTE
  unable to verify current time
  
  Environment-related note on the check machine. Not a package issue.

* checking DESCRIPTION meta-information ... NOTE
  License stub is invalid DCF.
  
  Standard note that sometimes appears with "MIT + file LICENSE".
  The LICENSE file contains the full MIT license text.

## Downstream dependencies
This is a new package; there are no reverse dependencies.
