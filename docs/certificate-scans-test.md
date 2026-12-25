# Test: is a scanned word-count certificate a predictor of a grant?

Status: **planned, 2026-12-25**, before any result. Nothing here is used live.

## What is read

Every word-count certificate in the paid, decided petitions of OT2017-25 and the
OT2026 petitions held on 2026-12-24, each read from its text layer and by OCR.

1. **Correcting counts.** A stored count changes only when two readings agree on
   another number, or a page is read by eye. A count is not changed for its effect
   on the forecast.
2. **The scan flag.** `scan` is TRUE when the certificate has no usable text layer
   (under 20 characters of text). A petition with no certificate is FALSE; it is
   already in the `unknown` word band.

## Rule

Add `scan` to the baseline (at-filing) model, everything else the same, with
corrected counts on both sides. Recommend it only if log loss is lower on **both**
OT2026 decided petitions and out-of-time (OT2019 on), and the out-of-time 95%
interval is clear of zero. The interval is required because this is a new feature,
not a data correction, and one of many that could have been tried.
