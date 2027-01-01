# rontl 0.1.0

First version.

* Added `ontl_catalog()`, which lists the datasets of the ONTL catalog, and `ontl_search()`, which filters them by name, description or slug.
* Added `ontl_meta()`, which describes the columns of a dataset.
* Added `ontl_get()`, which filters a dataset on the server and downloads the matching rows.
* Added `ontl_download()`, which saves the full-history file of a dataset, and `ontl_read_bulk()`, which reads it.
