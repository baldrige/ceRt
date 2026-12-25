# Test: is a scanned word-count certificate a predictor of a grant?

Status: **done, 2026-12-25: not adopted.** The rule was committed before any result.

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

## Result

12,544 of 12,546 certificates read. 2,177 of 13,533 training petitions have a
scanned one: 5.0% granted, against 4.1% of the rest. In the model the flag's
coefficient is +0.15 (p = 0.23).

| Test | n | log loss without | with `scan` | change (95% interval) |
|---|---|---|---|---|
| OT2026 decided | 415 | 0.07211 | 0.07172 | -0.00040 (-0.00118 to 0.00025) |
| **Out-of-time, OT2019-25** | 10,223 | 0.12886 | 0.12892 | **+0.00005** (-0.00008 to 0.00017) |

It had to be lower on both, with the out-of-time interval clear of zero. **No change.**

The counts: 79 stored counts corrected, 6 blanks filled, 10 blanked because the
certificate gives only a limit ("less than 9,000 words"). The plan said a count
changes only when two readings agree or a page is read by eye. Two readings can agree
on the wrong number on the page (9,000 the limit, 2016 the version of Word), so
certificates at those numbers were also checked against their text.
