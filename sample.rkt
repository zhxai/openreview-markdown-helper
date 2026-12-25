;; OpenReview Markdown Helper: the demo rebuttal shown at start-up.
;; Copyright (C) 2026  The OpenReview Markdown Helper authors
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

#lang racket/base
;; sample.rkt — the demo rebuttal shown at start-up. It exercises the
;; pitfalls the tool fixes or reports: `_{}`, `\%`, `<`, `*`, `~`, aligned
;; `\\`, `\(..\)`
;; and `\[..\]`, a bare environment, `<br>`, a blank line and trailing
;; spaces inside `$$`, a `~` pair, `\$5`, a code span with a formula and
;; an external image.

(provide sample)

(define sample
  (string-append
   #<<EOF
We thank all reviewers for their constructive comments.

**R1 – Accuracy (overall merit: 6)**

Our method reaches $\text{Acc}_{ours} = 98.2\%$ on all three datasets, compared to $\text{Acc}_{base} = 96.1\%$. The gain is consistent when $p < 0.05$, and $a * b$ is computed elementwise. We also attach results for $N \sim 100$ samples.

The full decomposition is:

$$
\begin{aligned}
F_1 &= \frac{2 \cdot P \cdot R}{P + R} \\
\Delta &= 2.1\% \\
\mathcal{L} &= \sum_{i=1}^{N} \ell_i
\end{aligned}
$$

The same holds for inline delimiters \(E = mc^2\) and \[ \frac{n(n+1)}{2} \].

A bare environment is typeset too:

\begin{align}
x &= 1 \\
y &= 2
\end{align}

**R2 – Missing baseline**

We added the baseline in Table 3.<br>The numbers improve by 1.2 points.
A display formula with a blank line and trailing spaces inside:

$$
a = b  

c = d
$$

See Fig.~2 and p.~5 for details; the setup costs about \$5 per run.
Inline code like `x_i = y_j` is shown verbatim and is not typeset.

![logo](https://example.org/logo.png)
EOF
   "\n"))

(module+ test
  (require rackunit racket/string)
  (check-equal? (substring sample 0 7) "We than")
  ;; the trailing spaces of the display formula survived
  (check-true (and (regexp-match (regexp-quote "a = b  \n") sample) #t))
  (check-true (string-suffix? sample "\n")))
