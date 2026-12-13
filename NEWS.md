# UtilsCytoRSV 0.2.0

* `sum_over_markers()` now supports `markers_to_keep` and returns the retained markers in the requested order.
* `subtract_background()` requires one control per group and preserves input columns.
* Frequency and proportion calculations respect warning settings and keep data frames intact.
* Cytometry plots handle shared minima and missing grid panels. Install optional plotting dependencies before use.
