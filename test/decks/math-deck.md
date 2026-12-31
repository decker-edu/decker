---
controls: true
menu: true
title: Custom LaTeX Macros
meta-data:
  - math-macros.yaml
---

# Custom LaTeX Macros {layout=columns}

## macros {.left}

$\vc{vc}$\
$\abs{abs}$\
$\norm{norm}$\
$\mt{mt}$\
$\qt{qt}$\
$\pt{pt}$\
$\textcolor{red}{red}$\
$\textcolor{red}red$


## Should look like this image {.right}

![](include/latex_macros.png){width="50%"}

# Test

`\begin{align*}   f(x) &= x^2\\   g(x) &= \frac{1}{x}\\   F(x) &= \int^a_b \frac{1}{3}x^3 \end{align*}`{=tex}

# test2

$$
  f(x) = x^2 \\
  g(x) = \frac{1}{x}\\
  F(x) = \int^a_b \frac{1}{3}x^3
$$

# test3

$$\lim_{x \to \infty} \exp(-x) = 0$$

# labeled equation

$$\begin{equation}
  E = mc^2
  \label{eq:einstein}
\end{equation}$$

# test4

  [$$
  \begin{eqnarray*}
  a &=& b \\
  a^2 &=& ab \\
  2a^2 &=& a^2 + ab \\
  2a^2-2ab &=& a^2 - ab \\
  2a(a-b) &=& a (a-b) \\
  2a &=& a \\
  2 &=& 1
  \end{eqnarray*}
  $$]{ .math-incremental }

::: footer
Reference label: $\eqref{eq:einstein}$
:::

# test5

This slide contains a math equation in the speaker notes. Press `s` to show it.

::: notes
Notes with math! $$\sum_i \pi^i \to \infty$$
:::

# test6

Test speaker notes again.

::: notes
Once more: $$\sum_i \pi^i \to \infty$$
:::

# Boldsymbol

## This should be less bold

$$\sum_i \pi^i \to \infty$$

## This should be bolder

$$\boldsymbol{\sum_i \pi^i \to \infty}$$

# Incremental: numbered align

::: math-incremental
$$
\begin{align}
  a &= b + c \label{eq:first} \\
    &= \begin{pmatrix} 1 & 2 \\ 3 & 4 \end{pmatrix} \notag \\
    &= d
\end{align}
$$
:::

Expected: three steps, one per row. Each number appears with its row. The
matrix row is a single step.

a11y toggle: reveal two rows, turn accessibility on and off again. The two
rows stay visible, the next step reveals the third.

# Incremental: align\* with matrix

::: math-incremental
$$
\begin{align*}
  A &= \begin{pmatrix} a & b \\ c & d \end{pmatrix} \\
  B &= A^2
\end{align*}
$$
:::

Expected: two steps. The matrix rows are not separate steps.

# Incremental: equation with aligned

::: math-incremental
$$
\begin{equation}
  \begin{aligned}
    f(x) &= (x+1)^2 \\
         &= x^2 + 2x + 1
  \end{aligned}
\end{equation}
$$
:::

Expected: two steps, one per row of `aligned`. The equation number is always
visible.

# Fragment macro

$$
  a + \fragment{b} + \fragment{c}
$$

Expected: $b$ and $c$ appear in two steps.

# Equation links

- Link to $\eqref{eq:first}$
- Link to $\eqref{eq:einstein}$

Expected: each link jumps to the slide containing the equation.

# Math in details

::: {.details summary="Equation inside details"}
$$
  \int_0^1 x^2 \, dx = \frac{1}{3}
$$
:::

Expected: rendered equation when opened, not raw TeX.
