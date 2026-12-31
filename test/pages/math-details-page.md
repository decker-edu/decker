---
title: Math in details
---

Pages typeset math inside details blocks only when the block is opened. This
page checks that equation numbering and labels survive that.

# Before

$$\begin{equation} a = b \label{eq:outside} \end{equation}$$

Expected at load: equation number (1).

::: {.details summary="Open me"}
$$\begin{equation} c = d \label{eq:inside} \end{equation}$$

Reference to outside: $\eqref{eq:outside}$

Expected after opening: equation number (3), not (1); the reference shows
(1), not (??).
:::

# After

$$\begin{equation} e = f \end{equation}$$

Reference to inside: $\eqref{eq:inside}$

Expected at load: equation number (2). The reference stays unresolved even
after opening the details block, since equations inside are typeset last.
