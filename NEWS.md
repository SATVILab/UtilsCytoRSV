# UtilsCytoRSV 0.2.1

* `sum_over_markers()` now supports `markers_to_keep` and returns the retained markers in the requested order.
* Inspect a panel with `infer_markers()` or supply it with `markers`. Aggregation checks that every combination has the same markers.
* `subtract_background()` requires one control per group and preserves input columns.
* Frequency and proportion calculations respect warning settings and keep data frames intact.
* Cytometry plots handle shared minima and missing grid panels. Install optional plotting dependencies before use.
