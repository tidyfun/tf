# duplicated (id, arg) error message (#311)

    Code
      tfd(dat$padded)
    Condition
      Error in `tfd()`:
      ! Can't create a <tfd> from `data`: duplicated (id, arg) pairs.
      x id 1 has `arg` 0 and 2 more than once (in identical rows).
      x id 2 has `arg` 0 and 2 more than once (in identical rows).
      i Common cause: long data with repeated ("padded") rows, e.g. a variable observed on a coarser grid than the others.
      i Keep only distinct (id, arg, value) rows, e.g. with `unique()` or `dplyr::distinct()` on these three columns.

---

    Code
      tfd(dat$irreg)
    Condition
      Error in `tfd()`:
      ! Can't create a <tfd> from `data`: duplicated (id, arg) pairs.
      x id "b" has `arg` 0.5 more than once (with different values).
      i Common cause: long data with repeated ("padded") rows, e.g. a variable observed on a coarser grid than the others.
      i Rows with different values at the same (id, arg) must be aggregated first (e.g. averaged), or indicate an error in the data.

---

    Code
      tfd(dat$many)
    Condition
      Error in `tfd()`:
      ! Can't create a <tfd> from `data`: duplicated (id, arg) pairs.
      x id "a" has `arg` 1, 2, 3, and 4 more than once (with different values).
      x id "b" has `arg` 1, 2, 3, and 4 more than once (with different values).
      x id "c" has `arg` 1, 2, 3, and 4 more than once (with different values).
      x id "d" has `arg` 1, 2, 3, and 4 more than once (with different values).
      x id "e" has `arg` 1, 2, 3, and 4 more than once (with different values).
      x ... and 3 other ids.
      i Common cause: long data with repeated ("padded") rows, e.g. a variable observed on a coarser grid than the others.
      i Rows with different values at the same (id, arg) must be aggregated first (e.g. averaged), or indicate an error in the data.

---

    Code
      tfd(dat$mixed)
    Condition
      Error in `tfd()`:
      ! Can't create a <tfd> from `data`: duplicated (id, arg) pairs.
      x id "a" has `arg` 1 more than once with different values, and `arg` 0 in identical rows.
      i Common cause: long data with repeated ("padded") rows, e.g. a variable observed on a coarser grid than the others.
      i Keep only distinct (id, arg, value) rows, e.g. with `unique()` or `dplyr::distinct()` on these three columns.
      i Rows with different values at the same (id, arg) must be aggregated first (e.g. averaged), or indicate an error in the data.

