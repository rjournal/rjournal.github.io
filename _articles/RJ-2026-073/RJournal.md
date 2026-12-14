---
abstract: |
  Randomized clinical trials (RCTs) remain the gold standard for
  evaluating the efficacy of new treatments. While traditional designs
  typically address binary or continuous outcomes, many clinical
  endpoints are inherently ordinal. The R package **OptOTrials**
  provides R functions for designing optimal two-stage RCTs with ordinal
  outcomes, supporting a range of statistical tests. The unified
  interface supports the score, Mann--Whitney--Wilcoxon, and win odds
  tests; futility-only or futility-and-superiority interim monitoring;
  and five optimality criteria. The package enables researchers to
  determine design parameters that target prespecified type I and type
  II error rates under the asymptotic approximation and reflect
  alternative sample-size objectives. The package also provides flexible
  evaluation tools via simulation studies, facilitating the comparison
  of different optimality criteria and test statistics. The examples and
  supporting analyses illustrate the workflow and assess computational
  cost, Monte Carlo precision, small-sample calibration of the
  asymptotic designs, and the handling of degenerate optima. The package
  is freely available on CRAN.
address:
- |
  Yeonhee Park\
  Department of Statistics, Sungkyunkwan University, Seoul, South Korea\
- |
  Yudi Wang\
  Department of Statistics, University of Wisconsin--Madison, Madison,
  WI, USA\
- |
  Zhanpeng Xu\
  Department of Statistics, University of Wisconsin--Madison, Madison,
  WI, USA\
author:
- by Yeonhee Park, Yudi Wang, and Zhanpeng Xu
bibliography:
- park-wang-xu.bib
title: "OptOTrials: An R Package for Designing and Simulating Optimal
  Two-Stage Clinical Trials for Ordered Categorical Data"
---

::: article
## Introduction

Randomized clinical trials (RCTs) are the cornerstone of evidence-based
medicine, providing the highest level of evidence for the efficacy and
safety of new treatments. Traditionally, RCT designs have predominantly
focused on binary (e.g., success/failure) or continuous (e.g., blood
pressure levels) outcomes. However, in many clinical settings, outcomes
are inherently ordinal, representing categories with a natural order but
not necessarily equidistant spacing. Examples of ordinal outcomes
include pain severity ratings (Farrar et al. 2010; Aicher et al. 2012),
cancer staging (Ashley et al. 2007; D'Amico et al. 2020), and functional
status scores ([Nelson et al.]{.nocase} 1983; Wu et al. 2000).

Over the past decades, numerous statistical approaches have been
proposed for designing two-stage or group-sequential RCTs with ordinal
endpoints, including methods based on proportional odds models and
nonparametric rank tests. These designs allow early stopping for
futility or superiority, potentially reducing the expected sample size
and trial duration while maintaining control of type I error and
achieving adequate power. This adaptive structure provides an
opportunity to stop earlier and can optimize resource use and maintain
high ethical standards. (Shuster et al. 2004) and (Nowak et al. 2022)
consider a multi-stage design based on the Mann--Whitney--Wilcoxon test
using the asymptotic canonical joint distribution. They specifically
provide an example of a minimax two-stage design. (Stallard and Cockey
2008) focus on the case where the response has three levels to propose a
two-stage design based on the likelihood ratio test for the vector of
the probabilities for the three categories. (Whitehead and Jaki 2009)
propose a two-stage design comparing three active treatments with a
control, using a Dunnett-type approach (Dunnett et al. 1984) and a
Mann--Whitney analysis. (Jaki et al. 2019) present the
[**MAMS**](https://CRAN.R-project.org/package=MAMS) package for
multi-arm multi-stage clinical trials with ordinal endpoints based on
score statistics. Recently, (Park 2025) proposes optimal two-stage
designs based on the Mann--Whitney--Wilcoxon test for ordinal outcomes.
This optimality governs the decision rule of the two-stage clinical
trials, aiming to minimize the expected sample size while satisfying
constraints on type I and type II errors, or alternatively, aiming to
minimize the maximum sample size.

The methods cited above address particular combinations of tests and
monitoring schemes. The **OptOTrials** R package brings these design
choices together in a unified and extensible workflow for optimal
two-stage RCTs with ordinal outcomes. The package supports multiple
statistical tests, offers options for futility-only or
futility-and-superiority monitoring, and accommodates five optimization
criteria for selecting design parameters. Users can conduct design
evaluation through built-in simulation functions, enabling
straightforward assessment of type I error, power, stopping
probabilities, and expected sample size under user-specified scenarios.
This paper describes the design calculations and software interface of
**OptOTrials**, demonstrates its usage through illustrative examples,
and evaluates its computational performance. It also examines Monte
Carlo precision and the accuracy of the asymptotic approximation in
small samples. By integrating advanced methodology with user-friendly
software, **OptOTrials** bridges the gap between statistical theory and
practical trial design. The aim is to make each design reproducible and
to report enough of its operating characteristics for trialists to judge
whether it is suitable for a particular application.

The remainder of this paper is organized as follows. We first describe
the optimal two-stage designs implemented in the package, including
options for early stopping due to futility or superiority of an
experimental treatment compared with a control. We then introduce the
two functions through which the package is used and present two
illustrative examples. A further section examines the properties a user
needs in order to rely on the results: computational cost, Monte Carlo
error, small-sample validity, and the interpretation of the decision
boundaries on an effect-size scale. A concluding discussion follows, and
the Appendix reviews comparative tests for ordered categorical data.

## Optimal two-stage clinical trial designs

Let $X \in \{1,2\}$ denote the treatment assignment, where $X=1$ and
$X=2$ indicate the control and experimental treatments, respectively.
Let $Y \in \{1,2,\ldots,J\}$ denote an ordered categorical outcome with
$J$ levels. Without loss of generality, $Y=1$ represents the most
favorable clinical outcome and $Y=J$ represents the least favorable
clinical outcome. Participants are randomized to the control and
experimental treatment groups in a $1:\lambda$ ratio, where $\lambda>0$.
For $i=1,2$, $j=1,2,\ldots,J$, and $k=1,2$, let $n_{ijk}$ denote the
cumulative number of patients in treatment group $i$ with outcome level
$j$ observed by analysis $k$. Let $n_{\cdot jk}=n_{1jk}+n_{2jk}$ denote
the total number of patients with outcome level $j$ observed by analysis
$k$. The cumulative sample sizes in the control and experimental
treatment groups at analysis $k$ are, respectively,
$n_{1\cdot k}=\sum_{j=1}^{J}n_{1jk}$ and
$n_{2\cdot k}=\sum_{j=1}^{J}n_{2jk}, \, k=1,2.$

The interim analysis is conducted at $k=1$, after $n_{1\cdot 1}$
patients in the control group and $n_{2\cdot 1}$ patients in the
experimental treatment group have been observed. If the trial continues,
the final analysis is conducted at $k=2$, after the cumulative sample
sizes reach $n_{1\cdot 2}$ and $n_{2\cdot 2}$ in the control and
experimental treatment groups, respectively. We test the null hypothesis
$H_0$ that the distribution of the ordered categorical outcome is the
same in the two groups against the one-sided alternative $H_a$ that the
experimental treatment shifts the distribution toward more favorable
categories. For $t \in \{S,M,W\}$, let $T_k^{(t)}$ denote the test
statistic at analysis $k$, where $t=S$, $M$, and $W$ correspond to the
score, Mann--Whitney--Wilcoxon, and win odds tests, respectively, and
$k=1$ and $2$ denote the interim and final analyses. The three test
statistics are described in the Appendix. Across the two monitoring
schemes, we use up to three prespecified thresholds. Let $t_{1f}^{(t)}$
denote the interim futility threshold, $t_{1s}^{(t)}$ the interim
superiority threshold, and $t_2^{(t)}$ the final superiority threshold.
We refer to a two-stage design that permits interim stopping for
futility only as an F design. A design that permits interim stopping for
either futility or superiority is referred to as an FS design. Under the
F design, the trial stops for futility if $T_1^{(t)} \leq t_{1f}^{(t)}$;
otherwise, it continues to the final analysis. Under the FS design, the
trial stops for futility if $T_1^{(t)} \leq t_{1f}^{(t)}$, stops for
superiority and rejects $H_0$ if $T_1^{(t)} > t_{1s}^{(t)}$, and
otherwise continues to the final analysis. If the trial continues, an
additional $n_{1\cdot 2}-n_{1\cdot 1}$ patients in the control group and
$n_{2\cdot 2}-n_{2\cdot 1}$ patients in the experimental treatment group
are enrolled. The final analysis is conducted after all planned patients
have completed follow-up, using the accumulated data from both stages.
We reject $H_0$ and conclude that the experimental treatment is superior
to the control if $T_2^{(t)} > t_2^{(t)}$; otherwise, we fail to reject
$H_0$. The interim stopping rules considered here are prespecified and
binding. Thus, reaching or falling below the futility threshold requires
the trial to stop in both the F and FS designs, and crossing the interim
superiority threshold requires the trial to stop and reject $H_0$ in the
FS design. The sample-size and operating-characteristic calculations,
including power and expected sample size, assume that these rules are
followed. If an interim futility decision is overridden, the implemented
procedure differs from the design evaluated here and its operating
characteristics require separate assessment.

Below, we extend the framework proposed by Park (2025) to incorporate a
broader range of statistical tests for ordinal endpoints, and provide
the details of the decision rules for the F and FS designs. For the
derivations, fix one test $t\in\{S,M,W\}$. For $0<c<1$, write
$z_c=\Phi^{-1}(1-c)$ for the upper-tail standard-normal critical value.
The Appendix writes the score statistic on the scale used by the
software as $\widetilde T_k^{(S)}$. Because its mean and variance are
both of order $n$, we use the normalized score statistic
$$T_k^{(S)}
=\frac{\widetilde T_k^{(S)}}{n_{\cdot\cdot k}^{(S)}}$$
in the design derivations. The Mann--Whitney--Wilcoxon and
win-probability statistics $T_k^{(M)}$ and $T_k^{(W)}$ defined in the
Appendix require no further normalization. For $h\in\{0,a\}$, where
$h=0$ and $h=a$ denote the null and alternative hypotheses,
respectively, let
$$\mu_{kh}^{(t)}
=\operatorname{E}\!\left(T_k^{(t)}\mid H_h\right),
\qquad
W_{kh}^{(t)}
=n_{\cdot\cdot k}^{(t)}
 \operatorname{Var}\!\left(T_k^{(t)}\mid H_h\right).$$
Under the asymptotic approximation, $T_k^{(t)}$ has mean
$\mu_{kh}^{(t)}$ and variance $W_{kh}^{(t)}/n_{\cdot\cdot k}^{(t)}$,
where $W_{kh}^{(t)}$ is the sample-size-independent variance factor.
These definitions are the same for all three tests and give the common
closed-form sample-size equations below. For the score test, the
software compares $\widetilde T_k^{(S)}$ with
$\widetilde t_k^{(S)}=n_{\cdot\cdot k}^{(S)}t_k^{(S)}$ and reports
$\widetilde t_k^{(S)}$; multiplying both sides of a decision inequality
by the positive sample size does not change the decision. Calculated
sample sizes are rounded up to integers for enrollment.

##### Futility monitoring design (F design)

An F design permits stopping for futility at the interim analysis. If
$T_1^{(t)} \leq t_{1f}^{(t)}$, the trial stops; otherwise it enrolls the
remaining second-stage participants. At the final analysis, after the
planned cumulative sample has been observed, $H_0$ is rejected if
$T_2^{(t)}>t_2^{(t)}$.

Let $\alpha_1$ and $\beta_1$ be given such that
$\Pr(T_1^{(t)} \leq t_{1f}^{(t)}|H_0) = 1-\alpha_1$ and
$\Pr(T_1^{(t)} > t_{1f}^{(t)}|H_a) = 1-\beta_1$. In other words,
$1-\alpha_1$ and $1-\beta_1$ denote the probabilities of a correct
decision at the interim analysis under the null hypothesis and the
alternative hypothesis, respectively. Then, by the definition of
$\alpha_1$ and $\beta_1$ and using the asymptotic normality of the test
statistic $T_1^{(t)}$, we obtain
$$\begin{equation}
\begin{aligned}
n_{\cdot\cdot 1}^{(t)}
&=\left(
\frac{z_{\alpha_1}\sqrt{W_{10}^{(t)}}
      +z_{\beta_1}\sqrt{W_{1a}^{(t)}}}
     {\mu_{1a}^{(t)}-\mu_{10}^{(t)}}
\right)^2,\\
t_{1f}^{(t)}
&=\mu_{10}^{(t)}
+z_{\alpha_1}\sqrt{\frac{W_{10}^{(t)}}{n_{\cdot\cdot 1}^{(t)}}}.
\end{aligned}
\label{frule}
\end{equation}   (\#eq:frule)$$
Assuming $\mu_{1a}^{(t)}>\mu_{10}^{(t)}$, Equation \@ref(eq:frule) is
valid only when $z_{\alpha_1}\sqrt{W_{10}^{(t)}}+
 z_{\beta_1}\sqrt{W_{1a}^{(t)}}>0$; otherwise, the two defining
normal-approximation equations cannot be satisfied simultaneously.
Assuming that the type I error rate is at most $\alpha$ and the expected
power is at least $1-\beta$, it suffices to have
$\Pr(T_2^{(t)} > t_2^{(t)} |H_0) = \alpha$ and
$\Pr(T_2^{(t)} > t_2^{(t)} |H_a) = 1-\beta_2$, where
$\beta_2= \beta - \beta_1$. Then, we obtain
$$\begin{equation}
\begin{aligned}
n_{\cdot\cdot 2}^{(t)}
&=\left(
\frac{z_{\alpha}\sqrt{W_{20}^{(t)}}
      +z_{\beta_2}\sqrt{W_{2a}^{(t)}}}
     {\mu_{2a}^{(t)}-\mu_{20}^{(t)}}
\right)^2,\\
t_2^{(t)}
&=\mu_{20}^{(t)}
+z_{\alpha}\sqrt{\frac{W_{20}^{(t)}}{n_{\cdot\cdot 2}^{(t)}}}.
\end{aligned}
\label{frule2}
\end{equation}   (\#eq:frule2)$$

##### Futility and superiority monitoring design (FS design)

An FS design permits stopping at the interim for either futility or
superiority. Specifically, the trial stops for futility when
$T_1^{(t)} \leq t_{1f}^{(t)}$, stops for superiority and rejects $H_0$
when $T_1^{(t)}>t_{1s}^{(t)}$, and otherwise continues. If it continues,
$H_0$ is rejected at the final analysis when $T_2^{(t)}>t_2^{(t)}$.

Let $1-\alpha_1$ and $1-\beta_3$ denote the probabilities of a correct
decision at the interim analysis under the null hypothesis and the
alternative hypothesis, respectively, i.e.,
$\Pr(T_1^{(t)} \leq t_{1f}^{(t)} | H_0) = 1-\alpha_1$ and
$\Pr(T_1^{(t)} > t_{1s}^{(t)} | H_a) = 1-\beta_3$. Let
$\alpha_2=\Pr(T_1^{(t)} > t_{1s}^{(t)} | H_0)$ and
$\beta_1 = \Pr(T_1^{(t)} \leq t_{1f}^{(t)} | H_a)$ be the probabilities
of an incorrect decision at the interim analysis under the null
hypothesis and the alternative hypothesis, respectively. Assuming that
the type I error rate is at most $\alpha$ and the expected power is at
least $1-\beta$, we set $\Pr(T_2^{(t)} > t_2^{(t)}| H_0)$ to be
$\alpha-\alpha_2$ and set $\Pr(T_2^{(t)} > t_2^{(t)} |H_a)$ to be
$1-(\beta-\beta_1)$. Therefore, we obtain the following
$$\begin{equation}
\label{fsrule1}
n_{\cdot\cdot 1}^{(t)}
=\left(
\frac{z_{\alpha_1}\sqrt{W_{10}^{(t)}}
      +z_{\beta_1}\sqrt{W_{1a}^{(t)}}}
     {\mu_{1a}^{(t)}-\mu_{10}^{(t)}}
\right)^2,
\end{equation}   (\#eq:fsrule1)$$

$$\begin{equation}
\begin{aligned}
t_{1f}^{(t)}
&=\mu_{10}^{(t)}
+z_{\alpha_1}\sqrt{\frac{W_{10}^{(t)}}{n_{\cdot\cdot 1}^{(t)}}},\\
t_{1s}^{(t)}
&=\mu_{10}^{(t)}
+z_{\alpha_2}\sqrt{\frac{W_{10}^{(t)}}{n_{\cdot\cdot 1}^{(t)}}},
\end{aligned}
\end{equation}$$

$$\begin{equation}
\label{fsrule}
\begin{aligned}
n_{\cdot\cdot 2}^{(t)}
&=\left(
\frac{z_{\alpha-\alpha_2}\sqrt{W_{20}^{(t)}}
      +z_{\beta-\beta_1}\sqrt{W_{2a}^{(t)}}}
     {\mu_{2a}^{(t)}-\mu_{20}^{(t)}}
\right)^2,\\
t_2^{(t)}
&=\mu_{20}^{(t)}
+z_{\alpha-\alpha_2}
 \sqrt{\frac{W_{20}^{(t)}}{n_{\cdot\cdot 2}^{(t)}}},
\end{aligned}
\end{equation}   (\#eq:fsrule)$$
where Equation \@ref(eq:fsrule1) is subject to the same feasibility
condition as Equation \@ref(eq:frule).

##### Choice of design parameters {#Choice of design parameters}

For notational simplicity, we omit the superscript $(t)$ from the
sample-size notation. Let $n_{\cdot\cdot k}
  =
  n_{1\cdot k}+n_{2\cdot k},
  \, k=1,2,$ denote the cumulative total sample size across the two
treatment groups at analysis $k$. Thus, $n_{\cdot\cdot 1}$ is the total
sample size at the interim analysis and $n_{\cdot\cdot 2}$ is the
maximum total sample size.

Let $\mathcal{C}^{(t)}$ denote the event that the trial continues after
the interim analysis. The realized total sample size can then be written
as $N
  =
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)
  I\left\{\mathcal{C}^{(t)}\right\}.$ Consequently, for $h\in\{0,a\}$,
$\mathrm{E}(N\mid H_h)
  =
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)
  \Pr\left(\mathcal{C}^{(t)}\mid H_h\right).$ For the F design,
$\mathcal{C}^{(t)}_{\mathrm{F}}
  =
  \left\{T_1^{(t)}>t_{1f}^{(t)}\right\}.$ By the definitions of
$\alpha_1$ and $\beta_1$,
$\Pr\left(\mathcal{C}^{(t)}_{\mathrm{F}}\mid H_0\right)
  =
  \alpha_1$ and $\Pr\left(\mathcal{C}^{(t)}_{\mathrm{F}}\mid H_a\right)
  =
  1-\beta_1.$ Therefore,
$$\begin{align*}
  \mathrm{EN}_0
  &\equiv
  \mathrm{E}(N\mid H_0)
  =
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)\alpha_1,\\
  \mathrm{EN}_a
  &\equiv
  \mathrm{E}(N\mid H_a)
  =
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)(1-\beta_1).
\end{align*}$$
For the FS design, $\mathcal{C}^{(t)}_{\mathrm{FS}}
  =
  \left\{
    t_{1f}^{(t)}
    <
    T_1^{(t)}
    \leq
    t_{1s}^{(t)}
  \right\}.$ Recall that $\beta_3
  =
  \Pr\left(
    T_1^{(t)}\leq t_{1s}^{(t)}
    \mid H_a
  \right).$ It follows that
$\Pr\left(\mathcal{C}^{(t)}_{\mathrm{FS}}\mid H_0\right)
  =
  \alpha_1-\alpha_2$ and
$\Pr\left(\mathcal{C}^{(t)}_{\mathrm{FS}}\mid H_a\right)
  =
  \beta_3-\beta_1.$ Therefore,
$$\begin{align*}
  \mathrm{EN}_0
  &=
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)
  (\alpha_1-\alpha_2),\\
  \mathrm{EN}_a
  &=
  n_{\cdot\cdot 1}
  +
  \left(n_{\cdot\cdot 2}-n_{\cdot\cdot 1}\right)
  (\beta_3-\beta_1).
\end{align*}$$
For both monitoring schemes, we define the equally weighted expected
sample size as $\mathrm{EN}
  =
  \frac{1}{2}\mathrm{EN}_0
  +
  \frac{1}{2}\mathrm{EN}_a,$ corresponding to equal weights for the null
and alternative scenarios.

The F design is indexed by the design parameters $\alpha_1$ and
$\beta_1$, whereas the FS design is indexed by $\alpha_1$, $\alpha_2$,
and $\beta_1$. For the FS design, $\beta_3$ is a derived probability
rather than an additional search parameter. Candidate designs are
required to satisfy $0<n_{\cdot\cdot 1}<n_{\cdot\cdot 2}.$ We select a
design according to one of the following five criteria:

1.  minimize $\mathrm{EN}_0$;

2.  minimize $\mathrm{EN}_a$;

3.  minimize $\mathrm{EN}$;

4.  among approximately balanced designs whose maximum sample size does
    not exceed that of the criterion-3 design, minimize $\mathrm{EN}_0$;

5.  among approximately balanced designs whose maximum sample size does
    not exceed that of the criterion-3 design, minimize
    $n_{\cdot\cdot 2}$.

Criterion 1 follows the expected-sample-size objective considered by
Simon (1989), and criteria 4 and 5 use an approximate balance condition
motivated by Ye and Shyr (2007). More precisely, a candidate is
considered approximately balanced when $0.48
  \leq
  \frac{\lceil n_{\cdot\cdot 1}\rceil}
       {\lceil n_{\cdot\cdot 2}\rceil}
  \leq
  0.52.$ Thus, the cumulative sample size at the interim analysis is
approximately one half of the maximum sample size, so that the numbers
enrolled before and after the interim analysis are approximately equal.
Criteria 1--3 minimize an expected sample size. Criteria 4 and 5 are
constrained balanced criteria. In particular, criterion 5 minimizes the
maximum sample size only within the set of approximately balanced
candidates and is therefore not an unrestricted minimax criterion.

## Toolbox overview

This article describes **OptOTrials** version 1.1.1, which is available
from CRAN and can be installed with

``` r
install.packages("OptOTrials")
```

The source code is maintained in a public repository at
<https://github.com/yeonheepark/OptOTrials>, where issues can also be
reported. The **OptOTrials** package implements procedures for
constructing and evaluating one- and two-stage, two-arm clinical trial
designs with ordered categorical outcomes. The package exports nine
functions. Six support the main user workflow: the primary functions
`rule()` and `op()`, the supporting function `design_table()`, and the
setup and diagnostic helpers `Proportional_odds_assumption()`,
`p2_fun()`, and `theta()`. Three advanced computational
helpers---`V_S.over.nk()`, `QR_fun()`, and `W_W()`---evaluate the
asymptotic variance quantities defined in the Appendix. They are
exported so that users can reproduce those calculations or evaluate
boundaries at a prespecified sample size.

The primary workflow consists of two functions. The `rule()` function
constructs a decision rule, with the test statistic and monitoring
scheme specified through the `test` and `stopping` arguments,
respectively. The `op()` function evaluates the operating
characteristics of a design returned by `rule()`. For example, a
futility-only design based on the Mann--Whitney--Wilcoxon test can be
constructed and evaluated as follows:

``` r
d <- rule(
  alpha, beta, p1, p2,
  test = "M",
  stopping = "F",
  criterion = 1
)

oc <- op(
  d,
  nsim = 10000,
  seed = 1234
)
```

Setting `stopping = "F"` constructs a design with futility monitoring at
the interim analysis, whereas `stopping = "FS"` constructs a design with
both futility and superiority monitoring. A single-stage design is
obtained by setting `stopping = "none"`. The object returned by `rule()`
has named components containing the stage-specific sample sizes and the
applicable decision thresholds. Its print method displays a labeled
summary and expresses the thresholds on an interpretable effect scale:
an implied odds-ratio scale for the score test and a win-odds scale for
the Mann--Whitney--Wilcoxon and win odds tests.

The `op()` function reports the estimated rejection probabilities under
the null and alternative hypotheses, together with the Monte Carlo
standard error (MCSE). It also reports the probabilities of stopping for
futility, stopping for superiority, and continuing to the second stage,
where applicable, as well as the expected total sample size. The
stopping and continuation probabilities are reported as Monte Carlo
point estimates.

The supporting function `design_table()` applies `rule()` and `op()`
across user-specified sets of tests and optimality criteria under a
selected monitoring scheme and returns one row per design in a data
frame. The arguments of `rule()`, `op()`, and `design_table()` are
described separately in the following subsections because the three
functions serve different purposes and do not share a common set of
arguments.

A package vignette, *Designing two-stage trials with ordered categorical
outcomes*, presents a complete worked example of the unified design and
evaluation workflow. It can be opened using `vignette("OptOTrials")`.

### Design generation

The `rule()` function constructs a decision rule for a single-stage or
two-stage design. Its required inputs are the target type I and type II
error rates, `alpha` and `beta`, and the control- and experimental-group
outcome probabilities, `p1` and `p2`. The `test` argument selects the
score test (`"S"`), the Mann--Whitney--Wilcoxon test (`"M"`), or the win
odds test (`"W"`). The `stopping` argument selects futility-only
monitoring (`"F"`), futility-and-superiority monitoring (`"FS"`), or a
single-stage design (`"none"`). For a two-stage design, `criterion`
selects one of the five optimality criteria described in the preceding
section. The `lambda` argument specifies the ratio of experimental- to
control-group sample sizes.

The function returns an object of class `OptOTrialsRule`. Its named
components include `n1`, the total sample size at the interim analysis;
`t1f`, the interim futility boundary; `t1s`, the interim superiority
boundary where applicable; `n2`, the maximum cumulative total sample
size; and `t2`, the final-analysis boundary. The `effect` component
reports the applicable boundaries on an effect-size scale: an implied
odds-ratio scale for the score test and a win-odds scale for the
Mann--Whitney--Wilcoxon and win odds tests.

The `on_degenerate` argument controls the handling of a degenerate
two-stage optimum. By default, `on_degenerate = "fallback"` causes
`rule()` to issue a warning and substitute the corresponding
single-stage design. The raw optimum may be retained explicitly for
diagnostic or comparative purposes. The `min_n1` argument is a software
diagnostic threshold, with a default of 10; it is not a claim that every
design with 10 stage-1 participants has an adequate normal
approximation. Users may raise it to reflect allocation, category
sparsity, and the calibration required for their application. The reason
that a degenerate optimum can arise under criterion 2 and its treatment
in the comparison tables are discussed in Example 1.

The following reproducible example constructs a futility-only design
based on the Mann--Whitney--Wilcoxon test:

``` r
> alpha <- 0.05
> beta <- 0.20
> p1 <- c(0.2, 0.5, 0.2, 0.1)
> p2 <- c(0.4, 0.3, 0.2, 0.1)
> d <- rule(
+   alpha, beta, p1, p2,
+   test = "M",
+   stopping = "F",
+   criterion = 1
+ )
> d
Optimal design for an ordered categorical outcome
-------------------------------------------------
Test          : Mann-Whitney-Wilcoxon test
Monitoring    : two-stage, futility only
Criterion     : 1 - minimise E(N | H0)
Error rates   : alpha = 0.050, beta = 0.200 (power 80.0%)
Allocation    : 1 : 1 (control : experimental)

Decision rule
  Stage 1: enroll 169 patients in total
    stop for futility     if T1 <= 0.0360
    otherwise continue to stage 2
  Stage 2: enroll up to 533 patients in total
    declare superiority   if T2 >  0.0760

Boundaries on the effect-size scale
  interim futility     threshold   0.0360  ->  win odds 1.075
  final analysis       threshold   0.0760  ->  win odds 1.165
```

The individual components remain accessible as `d$n1`, `d$t1f`, `d$n2`,
and `d$t2`. The complete design object can be passed directly to `op()`,
so the sample sizes and boundaries need not be entered again.

A single-stage design is obtained through the same interface by setting
`stopping = "none"`; it is not a separate version of the preceding F
design. The `criterion` argument is not used for a single-stage design.

``` r
> d_one <- rule(
+   alpha, beta, p1, p2,
+   test = "M",
+   stopping = "none"
+ )
> d_one
Optimal design for an ordered categorical outcome
-------------------------------------------------
Test          : Mann-Whitney-Wilcoxon test
Monitoring    : single stage
Error rates   : alpha = 0.050, beta = 0.200 (power 80.0%)
Allocation    : 1 : 1 (control : experimental)

Decision rule
  Enroll 368 patients in total
    declare superiority   if T  >  0.0920

Boundaries on the effect-size scale
  final analysis       threshold   0.0920  ->  win odds 1.203
```

For a score-test design, the supplied outcome distributions must satisfy
the proportional-odds condition. The `Proportional_odds_assumption()`
function evaluates this condition and, when it holds, returns the common
log odds ratio used in the score-test calculation. When it does not
hold, the function returns `NA`, provides an explanatory message, and
issues a warning. Correspondingly, `rule(..., test = "S")` does not
construct a score-test design when the condition fails and instead
raises an informative error.

``` r
> Proportional_odds_assumption(p1, p2)
The proportional odds assumption does not hold for the supplied probabilities.
It is not advisable to use the score test; consider the Mann-Whitney-Wilcoxon
test ("M") or the win odds test ("W").
[1] NA
Warning message:
Proportional odds assumption does not hold; returning NA.
```

### Performance evaluation

The `op()` function estimates the operating characteristics of a design
by Monte Carlo simulation. Its first argument is an object returned by
`rule()`, so the sample sizes, decision boundaries, test statistic, and
monitoring scheme do not need to be entered again. The `nsim` argument
specifies the number of simulation replicates, and the optional `seed`
argument makes the results reproducible. When a seed is supplied, the
random number generator is reset immediately before evaluating each of
the null and alternative scenarios. By default, the null scenario
assigns `p1` to both treatment groups, whereas the alternative scenario
uses `p1` for the control group and `p2` for the experimental group.
Optional `p1` and `p2` arguments can be supplied to `op()` to evaluate
the same decision rule under outcome probabilities other than those used
to construct it.

The returned object has class `OptOTrialsOC`. For each scenario, it
contains the estimated rejection probability and its MCSE, the
probabilities of stopping early for futility and superiority where
applicable, the probability of continuing to the second stage, and the
expected total sample size. It also provides the summaries `EN0` and
`ENa`, representing the expected sample sizes under the null and
alternative hypotheses, respectively, and
$\texttt{EN}=(\texttt{EN0}+\texttt{ENa})/2$.

Applying `op()` to the design `d` constructed above gives:

``` r
> oc <- op(d, nsim = 10000, seed = 1234)
> oc
Operating characteristics
-------------------------
Test          : Mann-Whitney-Wilcoxon test
Monitoring    : futility only
Criterion     : 1
Replicates    : 10000 (seed 1234)

Scenario        Reject H0 (MCSE)  Stop fut.  Stop super.     Continue      E(N)
H0 (type I)        0.038 (0.002)      0.667        0.000        0.333    290.03
Ha (power)         0.841 (0.004)      0.110        0.000        0.890    492.92

  EN0 = 290.03   ENa = 492.92   EN = 391.48
```

The first row reports the estimated type I error rate and expected
sample size under the null hypothesis. The second reports the estimated
power and expected sample size under the alternative hypothesis. MCSEs
are reported in parentheses for the rejection probabilities. The
futility, superiority, and continuation probabilities are Monte Carlo
point estimates. Because `d` is an F design, early stopping for
superiority is not part of its decision rule. Accordingly, the values in
the `Stop super.` column are structurally zero rather than estimated
probabilities of a possible superiority-stopping event. For an FS
design, the futility and superiority stopping probabilities are both
estimated and reported separately.

The `design_table()` function constructs and evaluates multiple designs
over user-specified vectors of tests and optimality criteria under a
selected monitoring scheme. It returns a data frame with one row for
each test--criterion combination and is used to construct the comparison
tables in the following section. When a raw degenerate optimum is
intentionally requested using `on_degenerate = "none"`, the row remains
in the table with `degenerate = TRUE`, but operating characteristics
that cannot be meaningfully simulated are reported as missing.

## Illustrative examples

For each example, the package searches a prespecified grid. In an F
design, $\alpha_1$ runs from $\alpha$ to 0.99 in increments of 0.02 and
$\beta_1$ from 0.01 to $\beta$ in increments of 0.01. In an FS design,
$\alpha_2$ runs from 0.01 to $\alpha-0.005$ in increments of 0.005, and
$\beta_1$ runs from 0.01 to $\beta-0.01$ in increments of 0.01. The
search evaluates the five criteria with target error rates $\alpha=0.05$
and $\beta=0.20$.

We evaluate each non-degenerate design with 10,000 Monte Carlo
replicates under each hypothesis. We report the rejection probability
under $H_0$ (denoted by $\hat{\alpha}$), power under $H_a$,
$\mathrm{EN}_0$, $\mathrm{EN}_a$, and
$\mathrm{EN}=(\mathrm{EN}_0+\mathrm{EN}_a)/2$. Expected sample sizes are
the mean realized accruals across replicates. The estimated rejection
probabilities $\hat{\alpha}$ and power are reported to three decimal
places. The three expected sample sizes, $\mathrm{EN}_0$,
$\mathrm{EN}_a$, and $\mathrm{EN}$, are reported to two decimal places,
each rounded independently from the full-precision simulation output, so
that the printed value of $\mathrm{EN}$ may differ by up to $0.01$ from
the average of the printed $\mathrm{EN}_0$ and $\mathrm{EN}_a$. Outcomes
are sampled with replacement from the category probabilities specified
for the control and experimental groups in each example.

Where possible, we also compare with the
[**MAMS**](https://CRAN.R-project.org/package=MAMS) package, which
supports multi-arm, multi-stage trials with ordinal endpoints under a
proportional-odds score-test model (Jaki et al. 2019). The comparison
uses a balanced two-stage allocation and O'Brien--Fleming or Pocock
boundary shapes (O'Brien and Fleming 1979; Pocock 1977). To implement
the F design with [**MAMS**](https://CRAN.R-project.org/package=MAMS),
we set the upper boundary to a large constant, such as 100. Without this
specification, [**MAMS**](https://CRAN.R-project.org/package=MAMS)
defaults to providing the decision rule for the FS design.

### Example 1

This stroke-trial example is adapted from Whitehead and Jaki (2009). The
Barthel index measures independence in basic activities of daily living
on a scale from 0 (complete dependence) to 100 (independence). The
version used in this example is scored in five-point increments. Thus,
the apparent gaps between the displayed ranges contain no attainable
scores: for example, 5--35 denotes the values $5,10,\ldots,35$, and
40--65 denotes $40,45,\ldots,65$. The scores are grouped into five
ranges, with death added as the least favorable sixth category. The
control probabilities, ordered from best to worst, are 0.075, 0.182,
0.319, 0.243, 0.015, and 0.166. Thus, 25.7% of control patients are in
the best two categories. The target alternative doubles that cumulative
probability to approximately 51.4%, corresponding to a proportional odds
ratio of approximately 3.06. The anticipated category probabilities for
a control group and an experimental treatment group are shown in
Table [1](#ex2prob){reference-type="ref" reference="ex2prob"}.

  --------------------------------------------------------------------------------------------
  Category                  I: 100   II: 70--95   III: 40--65   IV: 5--35   V: 0    VI: death
  ------------------------ -------- ------------ ------------- ----------- ------- -----------
  Control                   0.075      0.182         0.319        0.243     0.015     0.166

  Experimental treatment    0.199      0.315         0.292        0.127     0.006     0.061
  --------------------------------------------------------------------------------------------

  : (#tab:T1) Anticipated category probabilities in Example 1. In
  the version used here, the Barthel index is scored in five-point
  increments; categories I--V therefore cover all attainable nonfatal
  scores, and category VI is death. {#ex2prob}

First, we specify the target error rates $\alpha$ and $\beta$, and
hypothetical values under $H_0$ and $H_a$ denoted by `p1` and `p2`
below, respectively.

``` r
> alpha = 0.05; beta = 0.2; or = 3.06
> p1 = c(0.075, 0.182, 0.319, 0.243, 0.015, 0.166)  # control prob
> p2 = p2_fun(p1, log(or))  # experimental prob
> p2
[1]  0.198787354 0.315407570 0.291893178 0.126554038 0.006284439 0.061073421
```

Here `p2_fun` is a helper function in **OptOTrials** that constructs the
experimental-group category probabilities from the control probabilities
`p1` and a specified log odds ratio under the proportional odds model.

To report the table with the decision rules of the F designs and their
operating characteristics for all criteria and for methods "S",
representing the score test, and "M", representing the
Mann--Whitney--Wilcoxon test, we pass the test and criterion vectors to
`design_table`, which constructs each design with `rule` and evaluates
it with `op`. We consider the ratio $\lambda=1$ in this example. We set
`on_degenerate = "none"` so that the table reports the raw optimum
returned by each criterion, including the degenerate criterion-2 design
discussed below. This is not the default: both `rule` and `design_table`
default to `"fallback"`, under which a degenerate optimum is replaced by
the corresponding single-stage design and the substitution is reported.
The rows labeled 2$^*$ are that default in action, and are appended here
for comparison.

``` r
> results_df <- design_table(
+   alpha, beta, p1, p2,
+   tests = c("S", "M"),
+   criteria = 1:5,
+   stopping = "F",
+   nsim = 10000,
+   seed = 1234,
+   on_degenerate = "none",
+   digits = 3
+ )
```

The resulting decision rules and operating characteristics are reported
in Table [2](#ex1res){reference-type="ref" reference="ex1res"}, and the
corresponding interim stopping probabilities are reported in
Table [3](#ex1stop){reference-type="ref" reference="ex1stop"}. MCSEs are
shown in parentheses for the estimated rejection probabilities, that is,
the estimated type I error rate and power. The interim stopping and
continuation probabilities are reported as Monte Carlo point estimates.

+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| Test | Criterion | $n_{\cdot\cdot 1}$ | $t_{1f}$ | $n_{\cdot\cdot 2}$ | $t_2$ | $\hat{\alpha}$ | Power   | EN0   | ENa   | EN    |
|      |           |                    |          |                    |       | (MCSE)         | (MCSE)  |       |       |       |
+:====:+:=========:+===================:+=========:+===================:+======:+===============:+========:+======:+======:+======:+
| S    | 1         | 29                 | 0.654    | 91                 | 4.378 | 0.040 (0.002)  | 0.832   | 50.22 | 84.55 | 67.38 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| S    | 2         | 1                  | -0.009   | 65                 | 3.698 | ---            | ---     | ---   | ---   | ---   |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| S    | 2$^*$     | single stage, $n=63$, $t=3.645$                            | 0.050 (0.002)  | 0.796   | 63.00 | 63.00 | 63.00 |
|      |           |                                                            |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| S    | 3         | 31                 | -0.510   | 67                 | 3.753 | 0.054 (0.002)  | 0.815   | 53.53 | 66.32 | 59.92 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| S    | 4         | 34                 | -0.371   | 67                 | 3.753 | 0.053 (0.002)  | 0.818   | 53.46 | 66.28 | 59.87 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| S    | 5         | 32                 | -0.876   | 65                 | 3.698 | 0.053 (0.002)  | 0.805   | 55.27 | 64.71 | 59.99 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 1         | 28                 | 0.083    | 89                 | 0.196 | 0.040 (0.002)  | 0.832   | 49.14 | 82.47 | 65.80 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 2         | 1                  | -4.715   | 67                 | 0.226 | ---            | ---     | ---   | ---   | ---   |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 2$^*$     | single stage, $n=65$, $t=0.229$                            | 0.049 (0.002)  | 0.804   | 65.00 | 65.00 | 65.00 |
|      |           |                                                            |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 3         | 30                 | -0.058   | 69                 | 0.223 | 0.054 (0.002)  | 0.824   | 54.26 | 68.13 | 61.20 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 4         | 35                 | -0.024   | 69                 | 0.223 | 0.047 (0.002)  | 0.816   | 53.70 | 68.21 | 60.96 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+
| M    | 5         | 33                 | -0.087   | 67                 | 0.226 | 0.048 (0.002)  | 0.808   | 55.51 | 66.54 | 61.03 |
|      |           |                    |          |                    |       |                | (0.004) |       |       |       |
+------+-----------+--------------------+----------+--------------------+-------+----------------+---------+-------+-------+-------+

: (#tab:T2) Example 1: F designs, decision rules and simulated
operating characteristics over 10,000 replicates. Monte Carlo standard
errors in parentheses. Criterion 2 returns a degenerate design with
$n_{\cdot\cdot 1}=1$. Its operating characteristics are not reported,
because a stage-1 total of one patient cannot be allocated to two arms
and so cannot be simulated meaningfully; the row labeled 2$^*$ gives the
single-stage design that the package substitutes for it. The degeneracy
is discussed in the text. For the score-test rows, the reported
boundaries are on the software scale $\widetilde T_k^{(S)}$; for the
Mann--Whitney--Wilcoxon rows, they are on the $T_k^{(M)}$ scale.
{#ex1res}

  ----------------------------------------------------------------------------------------------------------------------------------------------------------------
   Test   Criterion    $\Pr(\text{stop futility}\mid H_0)$   $\Pr(\text{continue}\mid H_0)$   $\Pr(\text{stop futility}\mid H_a)$   $\Pr(\text{continue}\mid H_a)$
  ------ ----------- ------------------------------------- -------------------------------- ------------------------------------- --------------------------------
    S         1                                      0.658                            0.342                                 0.104                            0.896

    S         2                                        ---                              ---                                   ---                              ---

    S         3                                      0.374                            0.626                                 0.019                            0.981

    S         4                                      0.410                            0.590                                 0.022                            0.978

    S         5                                      0.295                            0.705                                 0.009                            0.991

    M         1                                      0.653                            0.347                                 0.107                            0.893

    M         2                                        ---                              ---                                   ---                              ---

    M         3                                      0.378                            0.622                                 0.022                            0.978

    M         4                                      0.450                            0.550                                 0.023                            0.977

    M         5                                      0.338                            0.662                                 0.013                            0.987
  ----------------------------------------------------------------------------------------------------------------------------------------------------------------

  : (#tab:T3) Example 1: interim stopping probabilities for the F
  designs. Only futility stopping is possible in an F design. The
  degenerate criterion-2 designs are not simulated, for the reason given
  in Table [2](#ex1res){reference-type="ref" reference="ex1res"}.
  {#ex1stop}

For both the score and Mann--Whitney--Wilcoxon tests, the raw
criterion-2 search selects $\alpha_1=0.99$ and $\beta_1=0.01$. Under the
upper-tail normal-quantile convention used in the sample-size equations,
the stage-1 quantile terms nearly cancel, giving an unrounded stage-1
sample size below one and $n_{\cdot\cdot 1}=1$ after rounding. The same
choice of $\beta_1$ gives $\mathrm{EN}_a=\mathrm{E}(N\mid H_a)
=0.01n_{\cdot\cdot 1}+0.99n_{\cdot\cdot 2}$, so the objective is
governed almost entirely by the maximum sample size and assigns
essentially no decision value to the interim analysis. For the
Mann--Whitney--Wilcoxon test, the numerator of Equation \@ref(eq:frule)
is also negative and the resulting futility boundary, $t_{1f}=-4.715$,
is outside its attainable range $[-1,1]$. These are boundary outputs of
the unconstrained search, not implementable two-stage designs.

A total stage-1 sample size of one cannot allocate participants to both
arms or support a between-group comparison. Nevertheless, an interim
analysis requires data cleaning and validation, controlled access to
comparative results, statistical review and, where applicable, data
monitoring committee review and documentation (U.S. Food and Drug
Administration 2019; [Mossop et al.]{.nocase} 2025). Because these
activities would add delay and effort without providing usable interim
evidence, the corresponding fixed single-stage design is more
appropriate. Tables [2](#ex1res){reference-type="ref"
reference="ex1res"} and [3](#ex1stop){reference-type="ref"
reference="ex1stop"} retain the raw outputs only for diagnosis through
`on_degenerate = "none"`; they are not simulated. The rows labeled $2^*$
show the single-stage designs returned by the default fallback and do
not represent a sixth optimality criterion.

The single-stage substitutes reported in the rows labeled $2^*$ can also
be constructed and evaluated directly through the unified interface:

``` r
> d_S <- rule(alpha, beta, p1, p2, test = "S", stopping = "none")
> d_S
Optimal design for an ordered categorical outcome
-------------------------------------------------
Test          : score test (proportional odds) 
Monitoring    : single stage 
Error rates   : alpha = 0.050, beta = 0.200 (power 80.0%)
Allocation    : 1 : 1 (control : experimental)

Decision rule
  Enroll 63 patients in total
    declare superiority   if T  >  3.6450

Boundaries on the effect-size scale
  final analysis       threshold   3.6450  ->  odds ratio 2.089

> op(d_S, nsim = 10000, seed = 1234)
Operating characteristics
-------------------------
Test          : score test (proportional odds) 
Monitoring    : single stage 
Replicates    : 10000  (seed 1234) 

Scenario        Reject H0 (MCSE)  Stop fut.  Stop super.     Continue      E(N)
H0 (type I)        0.050 (0.002)      0.000        0.000        1.000     63.00
Ha (power)         0.796 (0.004)      0.000        0.000        1.000     63.00

  EN0 = 63.00   ENa = 63.00   EN = 63.00
```

``` r
> d_M <- rule(alpha, beta, p1, p2, test = "M", stopping = "none")
> op(d_M, nsim = 10000, seed = 1234)
Scenario        Reject H0 (MCSE)  Stop fut.  Stop super.     Continue      E(N)
H0 (type I)        0.049 (0.002)      0.000        0.000        1.000     65.00
Ha (power)         0.804 (0.004)      0.000        0.000        1.000     65.00
```

The resulting decision rules and operating characteristics are reported
in the $2^*$ rows of Table [2](#ex1res){reference-type="ref"
reference="ex1res"}. The score-test design requires 63 participants and
uses a software-scale final threshold of 3.645, corresponding to an
implied odds ratio of 2.089. The Mann--Whitney--Wilcoxon design requires
65 participants and uses a final threshold of 0.229, corresponding to a
win odds of 1.594. Because these are single-stage designs, interim
futility, superiority, and continuation probabilities are not
applicable. Their expected sample sizes under the null and alternative
hypotheses are both equal to their respective fixed sample sizes.

Since the example satisfies the proportional odds assumption, we can
compare with the results obtained using the
[**MAMS**](https://CRAN.R-project.org/package=MAMS) R package (Jaki et
al. 2019). The code producing the comparison designs is

``` r
> library("MAMS")
> ordinal.mams(prob = p1, or = 3.06, or0 = 1, K = 1, J = 2, alpha = 0.05,
+              power = 0.8, r = c(1, 2), r0 = c(1, 2), ushape = "fixed",
+              ufix = 100, lshape = "obf", sample.size = TRUE)
```

with `lshape` set to `"pocock"` for the Pocock boundaries. The ordinal
endpoint requires `ordinal.mams` rather than the general `mams`
interface. To obtain a futility-only design, the upper boundary is fixed
at a large constant through `ushape = "fixed"` and `ufix = 100`; without
this, [**MAMS**](https://CRAN.R-project.org/package=MAMS) returns the
rule for the FS design. The call returns 16 patients per arm per stage,
so that $n_{\cdot\cdot 1} = 32$ and $n_{\cdot\cdot 2} = 64$, with lower
boundaries $l = (-2.3262,\, 1.6449)$ under `obf` and
$l = (-1.6448,\, 1.6448)$ under `pocock`. These values were verified
under [**MAMS**](https://CRAN.R-project.org/package=MAMS) 3.0.3. With
the O'Brien--Fleming boundary shape,
[**MAMS**](https://CRAN.R-project.org/package=MAMS) gives
$n_{\cdot\cdot1}=32$, $t_1=-2.326$, $n_{\cdot\cdot2}=64$, and
$t_2=1.645$; with the Pocock shape it gives the same sample sizes and
$t_1=-1.645$, $t_2=1.645$. The closest **OptOTrials** score-test
schedule is criterion 5 ($n_{\cdot\cdot1}=32$, $n_{\cdot\cdot2}=65$).
This comparison is descriptive because the packages use different
boundary constructions and selection criteria; it should not be
interpreted as showing that either method is uniformly preferable.

### Example 2

This example is taken from Kolassa (1995) and Shuster et al. (2004). The
outcome has three categories ordered from best to worst: (1) clinical
benefit without adverse effects (AEs), (2) clinical benefit with some
AEs, and (3) survival without clinical benefit and with AEs. Under the
standard treatment, the three category probabilities are each $1/3$;
under the target alternative, they are $1/2$, $1/3$, and $1/6$.

In this example, the proportional odds assumption does not hold, and we
therefore omit the score test (`"S"`) and use the
Mann--Whitney--Wilcoxon (`"M"`) and win odds (`"W"`) tests. The package
diagnostic confirms the violation for the specified probability vectors:

``` r
> p1 = c(1/3, 1/3, 1/3)  # control prob
> p2 = c(1/2, 1/3, 1/6)  # experimental prob
> Proportional_odds_assumption(p1, p2)
The proportional odds assumption does not hold for the supplied probabilities.
It is not advisable to use the score test; consider the Mann-Whitney-Wilcoxon
test ("M") or the win odds test ("W").
[1] NA
Warning message:
Proportional odds assumption does not hold; returning NA. 
```

The function explains the result itself and issues a warning, so the
condition cannot pass unnoticed in scripted use.

We construct the five FS designs for each rank-based test with
`design_table()`. Choosing the `"none"` degeneracy action retains any
raw optimum for inspection.

``` r
> alpha = 0.05; beta = 0.2
```

``` r
> results_df <- design_table(alpha, beta, p1, p2, tests = c("M", "W"),
+                            criteria = 1:5, stopping = "FS", nsim = 10000,
+                            seed = 1234, on_degenerate = "none", digits = 3)
> results_df
```

The results are shown in Table [4](#ex2res){reference-type="ref"
reference="ex2res"}. Table [5](#ex2stop){reference-type="ref"
reference="ex2stop"} reports the interim stopping probabilities
separately for futility and for superiority, rather than pooling them
into a single probability of stopping early. The M and W rows have
identical stage-specific sample sizes and nearly identical operating
characteristics, although their numerical boundaries differ because the
two statistics are reported on different scales. The Appendix gives the
exact affine relationship between the scales and explains the small
differences caused by rounding the boundaries before simulation.

  -------------------------------------------------------------------------------------------------------------------------------------------------------------
   Test   Criterion    $n_{\cdot\cdot 1}$   $t_{1f}$   $t_{1s}$   $n_{\cdot\cdot 2}$   $t_2$   $\hat{\alpha}$ (MCSE)    Power (MCSE)      EN0      ENa       EN
  ------ ----------- -------------------- ---------- ---------- -------------------- ------- ----------------------- --------------- -------- -------- --------
    M         1                        69      0.073      0.307                  232   0.125           0.035 (0.002)   0.835 (0.004)   114.80   170.71   142.76

    M         2                        83     -0.046      0.279                  162   0.150           0.045 (0.002)   0.819 (0.004)   133.34   136.48   134.91

    M         3                        75      0.009      0.294                  177   0.144           0.047 (0.002)   0.832 (0.004)   121.52   144.88   133.20

    M         4                        88      0.026      0.270                  177   0.144           0.040 (0.002)   0.836 (0.004)   123.96   143.93   133.95

    M         5                        83     -0.046      0.279                  162   0.150           0.045 (0.002)   0.819 (0.004)   133.34   136.48   134.91

    W         1                        69      0.536      0.653                  232   0.563           0.035 (0.002)   0.834 (0.004)   115.03   170.50   142.77

    W         2                        83      0.477      0.639                  162   0.575           0.046 (0.002)   0.819 (0.004)   133.32   136.22   134.77

    W         3                        75      0.505      0.647                  177   0.572           0.047 (0.002)   0.832 (0.004)   121.40   144.85   133.12

    W         4                        88      0.513      0.635                  177   0.572           0.040 (0.002)   0.836 (0.004)   123.96   143.93   133.95

    W         5                        83      0.477      0.639                  162   0.575           0.046 (0.002)   0.819 (0.004)   133.32   136.22   134.77
  -------------------------------------------------------------------------------------------------------------------------------------------------------------

  : (#tab:T4) Example 2: FS designs, decision rules and simulated
  operating characteristics over 10,000 replicates. Monte Carlo standard
  errors in parentheses. {#ex2res}

  --------------------------------------------------------------------------------------------------------------------------------------
   Test   Criterion    $\Pr(\text{fut.}\mid H_0)$   $\Pr(\text{sup.}\mid H_0)$   $\Pr(\text{fut.}\mid H_a)$   $\Pr(\text{sup.}\mid H_a)$
  ------ ----------- ---------------------------- ---------------------------- ---------------------------- ----------------------------
    M         1                             0.711                        0.008                        0.122                        0.254

    M         2                             0.353                        0.010                        0.012                        0.311

    M         3                             0.533                        0.011                        0.044                        0.271

    M         4                             0.587                        0.009                        0.041                        0.331

    M         5                             0.353                        0.010                        0.012                        0.311

    W         1                             0.710                        0.008                        0.122                        0.256

    W         2                             0.353                        0.010                        0.012                        0.315

    W         3                             0.534                        0.011                        0.044                        0.271

    W         4                             0.587                        0.009                        0.041                        0.331

    W         5                             0.353                        0.010                        0.012                        0.315
  --------------------------------------------------------------------------------------------------------------------------------------

  : (#tab:T5) Example 2: interim stopping probabilities for the FS
  designs, reported separately for futility and superiority. {#ex2stop}

To compare the designs under the same testing convention, we calculated
a single-stage M design using the same one-sided type I error rate of
0.05 and 80% power as the FS designs. With the outcome distributions in
this example, the unrounded total sample size is $n=144.673$, and
`rule(alpha, beta, p1, p2, test = "M", stopping = "none")` rounds this
up to $n=145$. All five M-test FS designs in
Table [4](#ex2res){reference-type="ref" reference="ex2res"} have larger
maximum sample sizes because part of each error probability is allocated
to the interim decisions, making the final-analysis requirements more
stringent. Their practical benefit is instead the opportunity to stop
early. In this example, their $\mathrm{EN}_0$ values (114.80--133.34)
and equally weighted $\mathrm{EN}$ values (133.20--142.76) are below
145, although the reduction is not uniform under the alternative;
criterion 1 has $\mathrm{EN}_a=170.71$.

## Properties of the designs and of the software

### Computational performance {#sec:timing}

We assessed the runtime of design construction and
operating-characteristic evaluation on a 2025 Mac Studio with an Apple
M3 Ultra processor and 512 GB of unified memory, running macOS Sequoia
15.6.1 and R 4.5.1. Design-search times are medians of five runs, and
simulation times are medians of three runs. The values are specific to
this computing environment; the accompanying reproduction script repeats
the timing experiments.

For the Mann--Whitney--Wilcoxon test with futility-only monitoring,
constructing the designs under all five criteria required 0.33 s for
$J=3$ outcome categories and 0.34 s for $J=8$, or approximately 0.07 s
per criterion. The similarity of these times indicates little
sensitivity to the number of categories over this limited range only.
The corresponding FS search, which involves a three-dimensional grid
over $\alpha_1$, $\alpha_2$, and $\beta_1$, required approximately
0.50 s for one criterion when $J=3$.

Operating-characteristic evaluation accounted for most of the runtime.
For the Mann--Whitney--Wilcoxon F design in Example 1, `op()` required
approximately 0.04 s, 0.40 s, and 4.00 s for `nsim`${}=1{,}000$,
$10{,}000$, and $100{,}000$, respectively. Runtime was therefore
approximately proportional to `nsim` over the range examined,
corresponding to about $20~\mu\mathrm{s}$ per replicate per hypothesis.

The complete Example 1 comparison, including construction of all 10
candidate designs and simulation of the eight non-degenerate designs
under both hypotheses with `nsim`${}=10{,}000$, required approximately
3.9 s. The two raw criterion-2 designs were constructed but not
simulated, as explained in Table [2](#ex1res){reference-type="ref"
reference="ex1res"}. Thus, the reported grid can be evaluated within
seconds on the system used here, while the number of simulation
replicates should be chosen according to the required Monte Carlo
precision.

### Monte Carlo error and calibration {#sec:mcse}

The simulated operating characteristics are subject to Monte Carlo
error. We report MCSE for the estimated rejection probabilities, that
is, the estimated type I error rate under $H_0$ and the estimated power
under $H_a$. The interim futility, superiority, and continuation
probabilities are reported as point estimates. For an estimated
probability $\hat{p}$ based on $\texttt{nsim}$ independent simulation
replicates, the MCSE is $\sqrt{\hat{p}(1-\hat{p})/\texttt{nsim}}$. At
$\texttt{nsim}=10{,}000$, the MCSE is approximately 0.002 for a
probability near 0.05 and 0.004 for a probability near 0.80. Thus, an
approximate 95% Monte Carlo interval for a type I error estimate near
0.05 has a half-width of about 0.004. Deviations of this magnitude from
the nominal level may reflect Monte Carlo variation.

Across the 18 non-degenerate designs in Examples 1 and 2, the estimated
type I error rates ranged from 0.035 to 0.054, compared with the nominal
level of 0.05. Fourteen of the 18 estimates were below 0.05, including
all 10 estimates in Example 2, whereas several estimates in Example 1
were slightly above 0.05. The procedures therefore appeared more often
conservative in these examples, but the direction and magnitude of the
deviation varied across the settings.

Monte Carlo variation alone does not explain the full range of the
estimates, particularly its lower end. Other possible contributors
include the asymptotic approximation, the discreteness of the ordinal
outcomes, and the rounding of sample sizes and decision boundaries used
by the software. Because the results are limited to the distributions
and designs examined, they do not support a general conclusion that the
procedures are systematically conservative or anti-conservative.

### Small-sample assessment of the asymptotic approximation

The design calculations use asymptotic normal approximations, whereas
the non-degenerate stage-1 total sample sizes in Example 1 range from 28
to 35. To assess the approximation at these sample sizes, we examined
the null rejection probability of the asymptotic critical value, with
smaller sample sizes included for comparison. For each total sample size
$n$, we used a 1:1 target allocation, assigning $\lceil n/2\rceil$
participants to the control group and the remainder to the experimental
group. We calculated the asymptotic critical value for the
Mann--Whitney--Wilcoxon test at a nominal one-sided level of 0.05 and
estimated the corresponding rejection probability using 50,000
independently simulated trials under $H_0$. This simulation evaluates
the finite-sample behavior of the asymptotic critical value
independently of the design optimization.

For the six-category distribution in Example 1, the estimated type I
error rates were 0.055, 0.052, 0.052, 0.051, and 0.050 at $n=10$, 20,
28, 35, and 100, respectively. For the three-category distribution in
Example 2, the corresponding estimates were 0.046, 0.048, 0.052, and
0.052 at $n=10$, 20, 28, and 35. The MCSEs were approximately 0.001. At
$n=28$ and $n=35$, the estimates ranged from 0.051 to 0.052 across the
two distributions. These findings provide limited support for the
adequacy of the asymptotic approximation at the stage-1 sample sizes
considered in Example 1, but do not establish small-sample validity for
other outcome distributions or allocation ratios.

These findings do not apply to the raw criterion-2 optimum with
$n_{\cdot\cdot 1}=1$, which lies outside any setting in which the
asymptotic approximation could reasonably be used.

For designs with smaller group sizes, sparse outcome categories,
strongly unbalanced category probabilities, or clinically important
decisions that are sensitive to small departures from the nominal error
rate, an exact or empirically calibrated procedure should be considered.

### Decision boundaries on interpretable effect-size scales {#sec:effectsize}

A decision boundary expressed only on the test-statistic scale may be
difficult to communicate. Accordingly, `rule()` reports each applicable
boundary on both its original scale and the corresponding effect-size
scale. The latter is a re-expression of the prespecified statistical
rule, not a separately chosen clinical threshold. These values may
facilitate communication with clinical collaborators and data monitoring
committees, but decisions to stop or continue a trial should consider
the full body of relevant evidence.

For the score test, let $t$ denote a boundary on the normalized design
scale at total sample size $n$, and let $\widetilde t=nt$ denote the
boundary reported by the software. Let $W_0$ denote the null variance
factor used in the design calculation. Under the asymptotic
approximation $E\{\widetilde T^{(S)}\}
\approx \log(\mathrm{OR})W_0n, %}$ the boundary is reported as the
approximate implied odds ratio $\mathrm{OR}_{\mathrm{boundary}}
=
\exp\{\widetilde t/(W_0n)\}
=\exp(t/W_0). %}$ For the Mann--Whitney--Wilcoxon test, $T^{(M)}$
estimates $\theta_M
=
\Pr(Y_E<Y_C)-\Pr(Y_E>Y_C),$ where smaller outcome categories are more
favorable. A boundary $t$ therefore corresponds to the win probability
$(1+t)/2$ and the win odds $(1+t)/(1-t).$ For the win odds test,
$T^{(W)}$ estimates the win probability directly, so a boundary $t$
corresponds to the win odds $t/(1-t).$ If the corresponding win
probability does not lie strictly between 0 and 1, `rule()` reports the
effect-size representation as not interpretable.

In Example 1, the alternative distribution was generated under a
proportional-odds model with an odds ratio of 3.06. For the criterion-1
score-test design, the interim futility boundary corresponds to an
approximate implied odds ratio of 1.33, and the final-analysis boundary
corresponds to an approximate implied odds ratio of 1.85. Thus, on the
implied effect scale, the design continues beyond the interim analysis
when the estimated effect exceeds approximately 1.33 and declares
superiority at the final analysis when it exceeds approximately 1.85.
For the corresponding criterion-1 Mann--Whitney--Wilcoxon design, the
interim futility and final-analysis boundaries correspond to win odds of
1.18 and 1.49, respectively. In Example 2, the win probability under the
alternative is $\theta_W
 =
 \Pr(Y_E<Y_C)+\frac{1}{2}\Pr(Y_E=Y_C)
 =
 0.611,$ giving a win odds of $\theta_W/(1-\theta_W)
 =
 1.571.$ For the criterion-3 FS design, the interim futility, interim
superiority, and final-analysis boundaries correspond to win odds of
1.02, 1.83, and 1.34, respectively. The Mann--Whitney--Wilcoxon and win
odds implementations express these boundaries on different
test-statistic scales but yield the same corresponding win-odds values.

## Summary

**OptOTrials** provides a unified interface for constructing and
simulating one- and two-stage designs with ordered categorical outcomes.
Its five optimality criteria allow designs to be selected according to
objectives involving expected sample size, maximum sample size, and
stage balance. The package detects degenerate solutions and reports
decision boundaries on interpretable effect-size scales.

The current implementation uses asymptotic normal approximations to
construct the designs and Monte Carlo simulation to evaluate their
operating characteristics. Exact or empirically calibrated design
procedures for ordered categorical outcomes are not implemented in
**OptOTrials**. Related work in other endpoint settings illustrates
methodological approaches that could inform future extensions. In
particular, Wilding et al. (2012) developed exact two-stage
Mann--Whitney designs for continuous rank-based endpoints, whereas Park
(2021) used numerical search and simulation-based estimates of the error
rates to construct two-stage designs for a single-arm median
time-to-event endpoint. Neither method is directly applicable to the
ordered categorical setting considered here. Adapting these approaches
would require additional methodological development, including
appropriate treatment of tied observations and derivation or estimation
of the joint distribution of the interim and final test statistics. Such
extensions may be particularly relevant when the accuracy of the
asymptotic approximation is uncertain, for example, when one treatment
group has a small interim sample size or when sparse category counts and
extensive ties may affect the normal approximation. The resulting
procedures would need to be evaluated for the prespecified outcome
distributions, sample sizes, and allocation ratio.

## Acknowledgements {#acknowledgements .unnumbered}

This research was supported by the National Research Foundation of Korea
(NRF) grant funded by the Korea government (MSIT) (RS-2025-02216235,
RS-2026-25473157).

## Appendix

We review three comparative tests for ordered categorical data in the
setting of two-arm randomized clinical trials: the score test, the
Mann--Whitney--Wilcoxon test, and the win odds test. These tests are
chosen for their relevance and effectiveness in evaluating treatment
effects and detecting significant differences in ordinal data within the
context of our study. We focus on using these tests for two-stage
clinical trials.

### Test based on the proportional odds model {#sec21}

The score test is derived from the proportional-odds (PO) model
(McCullagh 1980). For $i=1,2$ and $j=1,\ldots,J$, let $p_{ij}$ be the
probability of outcome level $j$ in treatment group $i$, and let
$Q_{ij}=\sum_{l=1}^j p_{il}$ be the probability of level $j$ or better.
For $j=1,\ldots,J-1$, define the cumulative log odds ratio
$\theta_{S,j}=\log\{Q_{2j}(1-Q_{1j})/[Q_{1j}(1-Q_{2j})]\}$. The
parameter $\theta_{S,j}$ measures the efficacy of the experimental
treatment against the control. Under the proportional odds assumption,
we have
$\theta_{S,1} = \theta_{S,2} = \cdots = \theta_{S,J-1} \equiv \theta_S$.
To argue that the experimental treatment is superior to the control, we
are interested in testing the null hypothesis $H_0: \theta_S = 0$ versus
the alternative hypothesis $H_a : \theta_S > 0$. The null hypothesis
corresponds to $Q_{1j} = Q_{2j}, j = 1, \ldots, J$, implying that there
is no difference between the control group and the experimental group.
The alternative hypothesis says $Q_{2j}(1-Q_{1j}) > Q_{1j}(1-Q_{2j})$,
i.e., the odds of achieving a $j$ or better level are greater for the
experimental treatment than for the control group.

For each $k = 1, 2$, the package uses the following rescaled score
statistic at the $k$th analysis (Whitehead 1993; Whitehead and Jaki
2009):
$$\begin{equation}
\label{scoretest.E}
\widetilde T_k^{(S)} = \frac{1}{n_{\cdot\cdot k}}\sum_{j = 1}^J n_{2jk} (U_{1jk} - L_{1jk}),
\end{equation}   (\#eq:scoretest-E)$$
where $n_{\cdot \cdot k} = \sum_{j = 1}^J (n_{1jk} + n_{2jk})$ denotes
the total sample size at the $k$th analysis,
$L_{1jk} = n_{11k} + n_{12k} + \cdots + n_{1,j-1,k}, j=2, \ldots, J$
denotes the lower cumulative totals of the control group at the $k$th
analysis ($L_{11k} = 0$), and
$U_{1jk} = n_{1,j+1,k} + \cdots + n_{1Jk}, j=1, \ldots, J-1$ denotes the
upper cumulative totals of the control group at the $k$th analysis
($U_{1Jk} = 0$). Under the large-sample score approximation of Whitehead
(1993), the rescaled score statistic in Equation \@ref(eq:scoretest-E)
has approximate mean $\theta_S V_k^{(S)}$ and variance $V_k^{(S)}$,
where
$$\begin{equation}
\label{scoretest.Var}
\operatorname{Var}(\widetilde T_k^{(S)}) \equiv
V_k^{(S)} \approx
\frac{n_{1\cdot k}n_{2\cdot k}}{3n_{\cdot \cdot k}}
\bigg\lbrack 1 - \sum_{j = 1}^J
\bigg(\frac{n_{\cdot jk}}{n_{\cdot\cdot k}} \bigg)^3
\bigg\rbrack.
\end{equation}   (\#eq:scoretest-Var)$$
Using the allocation ratio $1: \lambda$, we have
$n_{2\cdot k} = \lambda n_{1\cdot k}$, $k = 1, 2$ and
$$\operatorname{Var}(\widetilde T_k^{(S)}) \approx
\frac{\lambda n_{\cdot\cdot k}}{3(\lambda+1)^2}
\bigg\lbrack 1-\sum_{j=1}^J
\bigg(\frac{p_{1j}}{1+\lambda}
+ \frac{\lambda p_{2j}}{1+\lambda} \bigg)^3
\bigg\rbrack.$$
Consequently, for the normalized statistic
$T_k^{(S)}=\widetilde T_k^{(S)}/n_{\cdot\cdot k}$ used in the common
design equations,
$$W_{kh}^{(S)}=\frac{V_{kh}^{(S)}}{n_{\cdot\cdot k}}
\quad\text{and}\quad
\mu_{kh}^{(S)}\approx\theta_{S,h}W_{kh}^{(S)},$$
where $V_{kh}^{(S)}$ denotes the expression in
Equation \@ref(eq:scoretest-Var) evaluated under $H_h$, and
$\theta_{S,h}$ is the corresponding log odds ratio. With a fixed
allocation ratio and anticipated category probabilities, $W_{kh}^{(S)}$
does not depend on the sample size.

### Nonparametric tests {#sec22}

The Mann--Whitney--Wilcoxon test is a nonparametric test comparing two
independent samples based on the ranks of the observed ordered
categorical outcome. The test is also an effective and robust
alternative to parametric tests for comparing two independent samples,
especially in cases of skewed distributions or small sample sizes. It
provides a reliable method for assessing differences between groups
without the stringent assumptions required by parametric tests. The
package nevertheless uses a large-sample normal approximation, so the
statistic's nonparametric definition should not be read as a guarantee
of exact type I error control in small samples.

Let $F$ and $G$ be the distribution functions of $Y$ under the control
and experimental treatments, respectively. We are interested in testing
the null hypothesis $H_0: F(y) = G(y)$ versus the alternative hypothesis
$H_{a}: F(y) < G(y)$. Let $\eta$ and $\xi$ denote the random variables
of $Y$ for the experimental treatment group and the control group,
respectively, i.e., $\eta = [Y|X=2] \sim G$ and $\xi = [Y|X=1] \sim F$.
Define $\theta_M=\Pr(\eta<\xi)-\Pr(\eta>\xi)$. Under the null
hypothesis, we expect no difference in the distributions, so $\theta_M$
should be zero. When the alternative hypothesis is true, we expect that
a randomly selected subject in the experimental treatment is more likely
to have a better outcome than one from the control group, i.e., we have
$\theta_M>0$. Positive values of $\theta_M$ indicate that the
experimental treatment is likely effective against the control, while
negative values suggest the opposite. Thus, the value of $\theta_M$
provides a measure of the treatment effect.

To estimate $\theta_M$, we use sample data from both groups. Assuming
random samples $\eta_1, \ldots, \eta_{n_2}$ and
$\xi_1, \ldots, \xi_{n_1}$ from $G$ and $F$, respectively, the
Mann--Whitney--Wilcoxon test statistic ([Lehmann et al.]{.nocase} 1975;
Shuster et al. 2004) is defined as
$\sum_{m=1}^{n_1} \sum_{l=1}^{n_2} \{ I(\eta_l < \xi_m) - I(\eta_l > \xi_m) \}/(n_1 n_2)$.
By incorporating this approach within the two-stage design framework,
the corresponding observed frequencies for the $j$th level at the $k$th
analysis for treatment $i$, denoted by $n_{ijk}$, are used. For each
$k = 1, 2$, the Mann--Whitney--Wilcoxon test statistic (Shuster et al.
2004) used at the $k$th analysis is written as
$$\begin{equation}
\label{m}
T_k^{(M)} = \bigg[ \sum_{j=2}^J n_{1jk} \bigg(\sum_{l=1}^{j-1} n_{2lk}\bigg) -
\sum_{j=2}^J n_{2jk} \bigg(\sum_{l=1}^{j-1} n_{1lk} \bigg)
\bigg] / \bigg(\sum_{j=1}^J n_{1jk} \sum_{j=1}^J n_{2jk}\bigg).
\end{equation}   (\#eq:m)$$
Under $H_0$, the variance of $T_k^{(M)}$, accounting for tied
observations through the pooled category counts, is
$$\begin{equation*}
V_{k0}^{(M)} =
    \frac{\sum_j n_{\cdot jk} + 1}{3 \sum_j n_{1jk} \sum_j n_{2jk}} \bigg\{1- \frac{\sum_j (n_{\cdot jk}^3 - n_{\cdot jk})}{(\sum_j n_{\cdot jk})^3 - \sum_j n_{\cdot jk}}
\bigg\}.
\end{equation*}$$
The test statistic accounts for the proportion of all comparisons
leading to the superiority of the experimental treatment against the
control. Shuster et al. (2004) show that $E(T_k^{(M)})=\theta_M$ and
$\text{Var}(T_k^{(M)} )  \approx Q/n_{1\cdot k}+R/n_{2\cdot k}$, where
$$p^{+}=\sum_{j=1}^{J-1} p_{2j}\sum_{l=j+1}^J p_{1l},
\qquad 
p^{-}=\sum_{j=1}^{J-1}p_{1j}\sum_{l=j+1}^Jp_{2l},
\qquad 
\theta_M = p^+ - p^-,$$

$$\begin{equation*}
Q = \sum_{j=1}^{J-1} p_{1j}\bigg( \sum_{l=j+1}^J p_{2l} \bigg)^2 + \sum_{j=2}^Jp_{1j} \bigg( \sum_{l=1}^{j-1} p_{2l} \bigg)^2 - 2\sum_{j=2}^{J-1} p_{1j}(\sum_{l=1}^{j-1}p_{2l}) (\sum_{l=j+1}^Jp_{2l}) -\theta_M^2,
\end{equation*}$$
and
$$\begin{equation*}
R = \sum_{j=1}^{J-1} p_{2j} \bigg( \sum_{l=j+1}^J p_{1l}\bigg)^2 + \sum_{j=2}^J p_{2j} \bigg( \sum_{l=1}^{j-1} p_{1l} \bigg)^2 - 2\sum_{j=2}^{J-1} p_{2j} \bigg(\sum_{l=1}^{j-1}p_{1l} \bigg) \bigg( \sum_{l=j+1}^J p_{1l} \bigg) - \theta_M^2.
\end{equation*}$$
Accordingly, $\mu_{kh}^{(M)}=\theta_M$, with the quantities evaluated
under $H_h$, and, under the allocation ratio $1:\lambda$,
$W_{kh}^{(M)}\approx(1+\lambda)Q_h+(1+\lambda^{-1})R_h$.

The win odds test uses the same pairwise comparisons but splits tied
pairs equally between the groups. The win probability is defined as
$\theta_W = \Pr(\eta < \xi) + 0.5 \Pr(\eta = \xi)$, and the win odds is
defined as
$$\begin{equation*}
\kappa = \frac{\theta_W} {1-\theta_W}.
\end{equation*}$$
To demonstrate that the experimental treatment is superior to the
control in terms of treatment effect, we are interested in testing the
null hypothesis $H_0: \kappa=1$ versus the alternative hypothesis
$H_a: \kappa > 1$. The null hypothesis corresponds to $\theta_W=0.5$,
implying that there is no treatment effect for the win odds. Under the
alternative, $\theta_W>0.5$; equivalently,
$\Pr(\eta<\xi)>\Pr(\eta>\xi)$, because one half of the tie probability
contributes to each side of the comparison.

Suppose that we observe the samples $\xi_1, \ldots, \xi_{n_{1\cdot k}}$
for the control group and $\eta_1, \ldots, \eta_{n_{2\cdot k}}$ for the
experimental treatment group at the $k$th analysis, following the
convention used throughout that the first index denotes the control
group and the second the experimental group. Then, for each $k=1,2$, the
win probability (Gasparyan et al. 2021) is estimated by
$$\begin{equation}
\label{w}
T_k^{(W)} = \sum_{m=1}^{n_{1\cdot k}}\sum_{l=1}^{n_{2\cdot k}} \{ I(\eta_l < \xi_m) + 0.5 I(\eta_l=\xi_m)\} / (n_{1\cdot k}n_{2\cdot k}),
\end{equation}   (\#eq:w)$$
the average pairwise win score for the experimental group against the
control group. Gasparyan et al. (2021) give $E(T_k^{(W)})=\theta_W$ and
the variance estimator
$$\widehat V_k^{(W)} = \sum_{l=1}^{n_{2\cdot k}} (p_{lk}-T_k^{(W)})^2/n_{2\cdot k}^2 +
\sum_{m=1}^{n_{1\cdot k}} \{q_{mk}-(1-T_k^{(W)})\}^2/n_{1\cdot k}^2,$$
where
$p_{lk}=\sum_{m=1}^{n_{1\cdot k}} \{ I(\eta_l < \xi_m) + 0.5 I(\eta_l=\xi_m)\} / n_{1\cdot k}$
and
$q_{mk}=\sum_{l=1}^{n_{2\cdot k}} \{ I(\eta_l > \xi_m) + 0.5 I(\eta_l=\xi_m)\} / n_{2\cdot k}$.
For the design calculations, let $A_h$ and $B_h$ denote, under $H_h$,
the population variances of the conditional pairwise scores estimated by
$p_{lk}$ and $q_{mk}$, respectively. Then $\mu_{kh}^{(W)}=\theta_{W,h}$
and, under the allocation ratio $1:\lambda$,
$W_{kh}^{(W)}=n_{\cdot\cdot k}\operatorname{Var}(T_k^{(W)}\mid H_h)
\approx(1+\lambda^{-1})A_h+(1+\lambda)B_h$.

### Comments on the tests {#comments}

For an unadjusted two-group comparison, the PO score test is
asymptotically equivalent to the rank-based test (Whitehead 1993;
Harrell 2022). On the sample-statistic scales used here, the
relationship can be seen directly. The numerator in
Equation \@ref(eq:scoretest-E) is the numerator in Equation \@ref(eq:m);
hence
$$T_k^{(S)}
=\frac{n_{1\cdot k}n_{2\cdot k}}{n_{\cdot\cdot k}^{2}}
 T_k^{(M)}.$$
When the allocation ratio is exactly $1:\lambda$, the multiplier is
$\lambda/(1+\lambda)^2$. It is positive, so corresponding transformed
boundaries give the same sample decision. Equations \@ref(eq:m) and
\@ref(eq:w) give the exact affine relationship $2T_k^{(W)}=1+T_k^{(M)}$,
including when ties occur. At the population level, this gives
$\theta_M=2\theta_W-1$ and
$\operatorname{Var}(T_k^{(W)})=\operatorname{Var}(T_k^{(M)})/4$. The
mean difference and the standard deviations in the common sample-size
equations are therefore all multiplied by one half when moving from the
M scale to the W scale. Their ratio is unchanged, so the unrounded M and
W designs have identical sample sizes. Their numerical boundary values
differ because $T_k^{(M)}$ is on the interval $[-1,1]$, whereas
$T_k^{(W)}$ is on $[0,1]$; corresponding boundaries satisfy
$t_k^{(W)}=(1+t_k^{(M)})/2$. Thus, unrounded corresponding boundaries
yield the same decisions and operating characteristics. This explains
the matching sample sizes and nearly identical operating characteristics
in Tables [4](#ex2res){reference-type="ref" reference="ex2res"} and
[5](#ex2stop){reference-type="ref" reference="ex2stop"}; the small
reported differences result from rounding the boundaries before
simulation. The score-test design need not coincide with them because it
uses the local PO mean--information approximation in
Equations \@ref(eq:scoretest-E)--\@ref(eq:scoretest-Var), whereas the
Mann--Whitney--Wilcoxon and win-probability designs use their pairwise
effect parameters and projection variances.

Ties are intrinsic to ordered categorical outcomes and are handled
explicitly by each statistic. For the score test, observations in the
same category enter the cumulative category counts used in the
proportional-odds score and information formulas, so no separate
tie-breaking step is required (Whitehead 1993). For the
Mann--Whitney--Wilcoxon statistic, a tied pair contributes zero to
$T_k^{(M)}$, and its null variance includes the category-count tie
correction (Hollander et al. 2013). For the win probability, a tied pair
contributes one half to $T_k^{(W)}$, and the projection-based variance
estimator is calculated from the corresponding tie-inclusive pairwise
scores. These conventions preserve the affine relationship between
$T_k^{(M)}$ and $T_k^{(W)}$ without imposing an arbitrary ordering on
tied outcomes.

[yeonheepark@skku.edu](yeonheepark@skku.edu){.uri}
:::

::::::::::::::::::::::::::::::: {#refs .references .csl-bib-body .hanging-indent}
::: {#ref-aicher2012pain .csl-entry}
Aicher, B1, H Peil, B Peil, and HC Diener. 2012. "Pain Measurement:
Visual Analogue Scale (VAS) and Verbal Rating Scale (VRS) in Clinical
Trials with OTC Analgesics in Headache." *Cephalalgia* 32 (3): 185--97.
:::

::: {#ref-ashley2007preventing .csl-entry}
Ashley, Richard A, Brant A Inman, Jonathan C Routh, et al. 2007.
"Preventing Pain During Office Biopsy of the Prostate: A Single Center,
Prospective, Double-Blind, 3-Arm, Parallel Group, Randomized Clinical
Trial." *Cancer* 110 (8): 1708--14.
:::

::: {#ref-d2020ordinal .csl-entry}
D'Amico, Gennaro, Juan G Abraldes, Paola Rebora, Maria Grazia Valsecchi,
and Guadalupe Garcia-Tsao. 2020. "Ordinal Outcomes Are Superior to
Binary Outcomes for Designing and Evaluating Clinical Trials in
Compensated Cirrhosis." *Hepatology* 72 (3): 1029--42.
:::

::: {#ref-dunnett1984selection .csl-entry}
Dunnett, Charles W, T Santer, and A Tamhane. 1984. "Selection of the
Best Treatment in Comparison to a Control with an Application to a
Medical Trial." *Design of Experiments: Ranking and Selection* 47: 66.
:::

::: {#ref-farrar2010comparison .csl-entry}
Farrar, John T, Rosemary C Polomano, Jesse A Berlin, and Brian L Strom.
2010. "A Comparison of Change in the 0--10 Numeric Rating Scale to a
Pain Relief Scale and Global Medication Performance Scale in a
Short-Term Clinical Trial of Breakthrough Pain Intensity." *The Journal
of the American Society of Anesthesiologists* 112 (6): 1464--72.
:::

::: {#ref-gasparyan2021power .csl-entry}
Gasparyan, Samvel B, Elaine K Kowalewski, Folke Folkvaljon, et al. 2021.
"Power and Sample Size Calculation for the Win Odds Test: Application to
an Ordinal Endpoint in COVID-19 Trials." *Journal of Biopharmaceutical
Statistics* 31 (6): 765--87.
:::

::: {#ref-harrell2022equivalence .csl-entry}
Harrell, Frank. 2022. *Equivalence of Wilcoxon Statistic and
Proportional Odds Model*. Statistical Thinking (blog).
<https://www.fharrell.com/post/powilcoxon/>.
:::

::: {#ref-hollander2013nonparametric .csl-entry}
Hollander, Myles, Douglas A Wolfe, and Eric Chicken. 2013.
*Nonparametric Statistical Methods*. John Wiley & Sons.
:::

::: {#ref-MAMSR .csl-entry}
Jaki, Thomas, Philip Pallmann, and Dominic Magirr. 2019. "The r Package
MAMS for Designing Multi-Arm Multi-Stage Clinical Trials." *Journal of
Statistical Software* 88: 1--25.
:::

::: {#ref-kolassa1995comparison .csl-entry}
Kolassa, John E. 1995. "A Comparison of Size and Power Calculations for
the Wilcoxon Statistic for Ordered Categorical Data." *Statistics in
Medicine* 14 (14): 1577--81.
:::

::: {#ref-lehmann1975statistical .csl-entry}
[Lehmann, Erich Leo et al.]{.nocase} 1975. "Statistical Methods Based on
Ranks." *Nonparametrics. San Francisco, CA, Holden-Day*.
:::

::: {#ref-mccullagh1980regression .csl-entry}
McCullagh, Peter. 1980. "Regression Models for Ordinal Data." *Journal
of the Royal Statistical Society: Series B (Methodological)* 42 (2):
109--27.
:::

::: {#ref-mossop2025interim .csl-entry}
[Mossop, Helen, Zoë Walmsley, Nina Wilson, et al.]{.nocase} 2025.
"Practical Guidance for Conducting High-Quality and Rapid Interim
Analyses in Adaptive Clinical Trials." *BMC Medicine* 23: 528.
<https://doi.org/10.1186/s12916-025-04362-x>.
:::

::: {#ref-nelson1983functional .csl-entry}
[Nelson, Eugene, Beach Conger, Richard Douglass, et al.]{.nocase} 1983.
"Functional Health Status Levels of Primary Care Patients." *Jama* 249
(24): 3331--38.
:::

::: {#ref-nowak2022group .csl-entry}
Nowak, Claus P, Tobias Mütze, and Frank Konietschke. 2022. "Group
Sequential Methods for the Mann-Whitney Parameter." *Statistical Methods
in Medical Research* 31 (10): 2004--20.
:::

::: {#ref-o1979multiple .csl-entry}
O'Brien, Peter C, and Thomas R Fleming. 1979. "A Multiple Testing
Procedure for Clinical Trials." *Biometrics* 35 (3): 549--56.
:::

::: {#ref-park2021optimal .csl-entry}
Park, Yeonhee. 2021. "Optimal Two-Stage Design of Single Arm Phase II
Clinical Trials Based on Median Event Time Test." *PLOS ONE* 16 (2):
e0246448.
:::

::: {#ref-park2025optimal .csl-entry}
Park, Yeonhee. 2025. "Optimal Two-Stage Group Sequential Designs Based
on Mann-Whitney-Wilcoxon Test." *PLOS ONE* 20 (2): e0318211.
:::

::: {#ref-pocock1977group .csl-entry}
Pocock, Stuart J. 1977. "Group Sequential Methods in the Design and
Analysis of Clinical Trials." *Biometrika* 64 (2): 191--99.
:::

::: {#ref-shuster2004design .csl-entry}
Shuster, Jonathan J, Myron N Chang, and Lili Tian. 2004. "Design of
Group Sequential Clinical Trials with Ordinal Categorical Data Based on
the Mann--Whitney--Wilcoxon Test." *Sequential Analysis* 23 (3):
413--26.
:::

::: {#ref-Simon1989 .csl-entry}
Simon, Richard. 1989. "Optimal Two-Stage Designs for Phase II Clinical
Trials." *Controlled Clinical Trials* 10 (1): 1--10.
:::

::: {#ref-stallard2008two .csl-entry}
Stallard, Nigel, and Louise Cockey. 2008. "Two-Stage Designs for Phase
II Cancer Trials with Ordinal Responses." *Contemporary Clinical Trials*
29 (6): 896--904.
:::

::: {#ref-fda2019adaptive .csl-entry}
U.S. Food and Drug Administration. 2019. *Adaptive Designs for Clinical
Trials of Drugs and Biologics: Guidance for Industry*. Silver Spring,
MD. <https://www.fda.gov/media/78495/download>.
:::

::: {#ref-whitehead1993sample .csl-entry}
Whitehead, John. 1993. "Sample Size Calculations for Ordered Categorical
Data." *Statistics in Medicine* 12 (24): 2257--71.
:::

::: {#ref-whitehead2009one .csl-entry}
Whitehead, John, and Thomas Jaki. 2009. "One-and Two-Stage Design
Proposals for a Phase II Trial Comparing Three Active Treatments with
Control Using an Ordered Categorical Endpoint." *Statistics in Medicine*
28 (5): 828--47.
:::

::: {#ref-wilding2012exact .csl-entry}
Wilding, Gregory E, Guogen Shan, and Alan D Hutson. 2012. "Exact
Two-Stage Designs for Phase II Activity Trials with Rank-Based
Endpoints." *Contemporary Clinical Trials* 33 (2): 332--41.
:::

::: {#ref-wu2000predicting .csl-entry}
Wu, Albert W, Yutaka Yasui, Carlos Alzola, et al. 2000. "Predicting
Functional Status Outcomes in Hospitalized Patients Aged 80 Years and
Older." *Journal of the American Geriatrics Society* 48 (S1): S6--15.
:::

::: {#ref-ye2007balanced .csl-entry}
Ye, Fei, and Yu Shyr. 2007. "Balanced Two-Stage Designs for Phase II
Clinical Trials." *Clinical Trials* 4 (5): 514--24.
:::
:::::::::::::::::::::::::::::::
