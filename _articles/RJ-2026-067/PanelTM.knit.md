---
title: 'PanelTM: An R Package for Two- and Three-Way Dynamic Panel Threshold Regression
  Models'
date: '2026-10-26'
description: |
  This paper presents the R package PanelTM, which provides a flexible framework for estimating dynamic panel threshold models, supporting both two-way and three-way data structures. The package implements a first-differenced generalized method of moments estimator based on instrumental variables, allowing for both exogenous and endogenous regressors. A key feature of PanelTM is its support for three-way panel structures, where threshold parameters may vary across the third dimension, enabling flexible modeling of regime switches in multidimensional panels. Moreover, the package allows the threshold variable to be specified as a lagged dependent variable. Beyond estimation, PanelTM provides utilities for change point identification at the time-series level and includes routines for testing threshold effects. In addition, simulation and performance evaluation tools to facilitate Monte Carlo validation and sensitivity analysis are implemented. PanelTM is designed for applications in which structural breaks and nonlinear dynamics are expected in panel data, such as productivity and firm dynamics, finance, and biological or sensor measurements.
draft: yes
author:
- name: F. Marta L. Di Lascio
  affiliation: Faculty of Economics and Management, Free University of Bozen-Bolzano
  address: Piazza Università 1, Bolzano-Bozen, Italy
  orcid_id: 0000-0002-9297-4261
  email: Marta.DiLascio@unibz.it
- name: Selene Perazzini
  email: selene.perazzini@alumni.imtlucca.it
  orcid_id: 0000-0003-0292-9975
type: package
output:
  distill::distill_article:
    self_contained: yes
    toc: no
    number_sections: yes
bibliography: refs.bib
header-includes:
- \usepackage{bm}
- \usepackage{dsfont}
- \usepackage{enumerate}
- \usepackage{chngcntr}
- \counterwithout{equation}{section}
- \renewcommand{\theequation}{\arabic{equation}}
- \usepackage{xcolor}
- \usepackage{multirow}
journal:
  title: The R Journal
  issn: 2073-4859
  firstpage: 1.0
  lastpage: ~
slug: PanelTM
pdf_url: PanelTM.pdf
creative_commons: CC BY
packages:
  cran:
  - plm
  - OrthoPanels
  - pdynmc
  - panelr
  - lme4
  - pdR
  - PanelTM
  bioc: []
CTV:
- CausalInference
- ClinicalTrials
- Econometrics
- Environmetrics
- MixedModels
- Psychometrics
- SpatioTemporal
csl: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/library/rjtools/rjournal.csl

---





# Introduction

Threshold regression models for panel data have attracted growing interest due to their ability to detect structural breaks and to capture asymmetric effects of explanatory variables relative to a threshold variable. These models are particularly suited to identifying nonlinear dynamics and regime-dependent behavior in complex datasets. Methodological progress in this area has ranged from early self-exciting threshold autoregressive models [@Tong90; @Hansen00] to the more recent dynamic panel threshold models with endogenous transition variables proposed by @Seo16. Despite these developments, software tools for estimating threshold models for panel data remain relatively scarce, especially when compared to the broad range of packages available for time series and cross-sectional data. 

Among existing software, R stands out for its extensive list of packages tailored to panel data analysis. The most widely used is \CRANpkg{plm} [@CroissantMillo2008], which provides a comprehensive framework for estimating static and dynamic panel models. Additional packages include \CRANpkg{OrthoPanels} [@OrthoPanels], which implements the orthogonal reparameterization for dynamic models by @Lancaster2002; \CRANpkg{pdynmc} [@FritschPuaSchnurbus2021], for linear dynamic panel estimation; and \CRANpkg{panelr} [@panelr], focused on general regression models with panel structures. While not specific to panel data, packages such as \CRANpkg{lme4} [@Bates2015] also offer tools applicable to panel-like structures through multilevel modeling. Nevertheless, none of these packages support threshold regression, with the exception of \CRANpkg{pdR} [@pdR], which estimates the non-dynamic panel threshold model by @Hansen99. Classical threshold models of this kind assume static specifications and homogeneity in threshold effects. By contrast, more recent approaches, such as @Seo16, allow for endogenous thresholds and dynamic elements, enabling the analysis of both temporal and cross-sectional heterogeneity. An implementation of @Seo16’s method is available in Stata via the `xthenreg` command [@Seoetal19], which performs first-differenced (FD) generalized method of moments (GMM) estimation for dynamic panel threshold models. While this implementation is useful, it is limited to two-dimensional panel structures and does not accommodate three-way panel data. Moreover, Stata is proprietary software, which may limit accessibility for researchers operating in open-source environments. 

The R package \CRANpkg{PanelTM} addresses the aforementioned limitations by providing a flexible framework for estimating two- and three-way dynamic panel threshold regression models. The support for three-way panels constitutes a novel contribution. To date, no existing threshold regression framework allows for panel data with three dimensions in which the threshold parameters are not assumed to be common across all time series, despite the growing interest in multi-dimensional panel models [see, e.g., @Matyas97; @Matyas17; @Balazsi18]. The core methodology implemented in \CRANpkg{PanelTM} builds on the FD-IV-GMM estimator introduced by @Seo16 and its adaptation to three-way panels by @DiLascio2026, which is relevant in applications where threshold effects may differ along a third dimension. The package allows for time-varying regressors (either exogenous or endogenous), lagged dependent variables as transition variables, and, for three-way panels, a threshold parameter that varies across the third dimension of the data structure. This provides researchers with a powerful and versatile tool to detect and interpret structural breaks in panel data, especially when traditional methods are either infeasible or misspecified due to restrictive assumptions on threshold homogeneity or exogeneity. In addition to panel regression, the package offers a simple tool to identify the change point in the time series based on the threshold variable. The related literature is extensive [see, e.g., @Horvath; @Chan; @Cho] but, to the best of our knowledge, there remains a gap in change point detection in three-way panel data with temporal dynamics and thresholds varying across time series. The main differences between \CRANpkg{PanelTM} and the other main software implementations of panel regression discussed above are summarized in Table \@ref(tab:packcomp). 

<div class="layout-chunk" data-layout="l-body">

Table: (\#tab:packcomp)Comparison of selected R and Stata software implementations for panel models.

|Feature                  | plm | pdR | PanelTM | xthenreg |
|:------------------------|:---:|:---:|:-------:|:--------:|
|Dynamic panel models     |  X  |     |    X    |    X     |
|Panel threshold models   |     |  X  |    X    |    X     |
|Threshold-effect testing |     |  X  |    X    |    X     |
|Three-way panel models   |     |     |    X    |          |
|Change point detection   |     |     |    X    |          |
|Open source              |  X  |  X  |    X    |          |

</div>



In this paper, we present the theoretical foundations and computational implementation of the \CRANpkg{PanelTM} R package. Section 2 introduces the model specification, the GMM estimation procedure, the associated asymptotic properties, and the testing procedure for threshold effects. Section 3 illustrates the usage and potential applications of the package. Section 4 discusses computational aspects. Section 5 concludes the manuscript.

# Methods
The package provides estimation routines for two classes of dynamic panel threshold models: a two-way specification corresponding to @Seo16 and a three-way extension developed in @DiLascio2026. This estimation procedure allows for potentially endogenous regressors and threshold variables while accounting for unobserved individual heterogeneity. Specifically, the estimator for dynamic panel threshold models proposed by @Seo16 leverages the first-difference transformation to eliminate time-invariant individual effects and instrumental variables to address endogeneity. @DiLascio2026 extend the approach of @Seo16 to a three-way panel structure, allowing threshold parameters to vary across levels of the additional dimension. Although alternative estimation strategies are available for two-way dynamic panel models, extending them to the three-way threshold setting considered here would require further methodological developments. To the best of our knowledge, this is the only approach currently available for dynamic panel threshold regression with this multi-way structure.

In this section, we focus on the three-way model, noting that the two-way case is obtained when the third dimension is degenerate (\(J=1\)). Estimation is carried out separately for each level \(j\), exploiting independence across the third dimension.

Let \(i = 1, \dots, n\), \(t = 1, \dots, T\), and \(j = 1, \dots, J\). The model is given by

\begin{align}
y_{ijt} &= (1, \boldsymbol{x}_{ijt}^\prime)\boldsymbol{\phi}_{1j}\,\boldsymbol{1}\{ q_{ijt} \le \gamma_j \} 
        + (1, \boldsymbol{x}_{ijt}^\prime)\boldsymbol{\phi}_{2j}\,\boldsymbol{1}\{ q_{ijt} > \gamma_j \}
        + \varepsilon_{ijt}, \\
\varepsilon_{ijt} &= \mu_i + \lambda_j + \nu_{ijt}. \nonumber
(\#eq:model)
\end{align}

where \(y_{ijt}\) is the value of the dependent variable observed on the \(i\)-th statistical unit at time \(t\) for the \(j\)-th value of the third way, \(\boldsymbol{x}_{ijt}\) is a vector of \(k_1\) time-varying (exogenous or endogenous) regressors, which may include lags of the dependent variable, \(\boldsymbol{\phi}_{1j}=\left(\phi_{1j}^{(1)},\dots,\phi_{1j}^{(k_1+1)}\right)\) and \(\boldsymbol{\phi}_{2j}=\left(\phi_{2j}^{(1)},\dots,\phi_{2j}^{(k_1+1)}\right)\) are the intercept and slope parameter vectors for the lower and upper regimes, respectively, at the \(j\)-th level. \(\boldsymbol{1}\) is the indicator function that captures the change in regime and is defined by the transition variable \(q_{ijt}\) and the threshold parameter \(\gamma_j\) that can vary by \(j\). \(\varepsilon_{ijt}\) is the error term that is defined as the sum of three components: the unobserved individual fixed effect \(\mu_{i}\), the unobserved third-way fixed effect \(\lambda_j\), and a zero-mean random error \(\nu_{ijt}\) such that \(E\left( \nu_{ijt} | \mathcal{F}_{t-1} \right) = 0\), where \(\mathcal{F}_{t}\) is a natural filtration at time \(t\). 

The \CRANpkg{PanelTM} package implements an instrumental-variable (IV) GMM estimator where the estimating equation is in first differences. For each level \(j\), the first-differenced model is:

\begin{equation}
\Delta y_{ijt}
=
\boldsymbol{\beta}_j^\prime \Delta \boldsymbol{x}_{ijt}
+
\boldsymbol{\delta}_j^\prime
\boldsymbol{X}_{ijt}^\prime
\boldsymbol{1}_{ijt}(\gamma_j)
+
\Delta \varepsilon_{ijt},
(\#eq:fdmodel)
\end{equation}

where \(\boldsymbol{\beta}_j\) collects the slope coefficients in the lower regime, \(\boldsymbol{\delta}_j = \boldsymbol{\phi}_{2j} - \boldsymbol{\phi}_{1j}\),

\begin{equation*}
\boldsymbol{X}_{ijt} = \left( \begin{array}{cc} \left( 1, \boldsymbol{x}^{\prime}_{ijt} \right)\\ \left( 1, \boldsymbol{x}^{\prime}_{ij(t-1)} \right) \end{array}\right) \quad \text{and} \quad \boldsymbol{1}_{ijt} (\gamma_j) = \left(\begin{array}{cc} \boldsymbol{1}\{q_{ij(t)} > \gamma_j\}\\ - \boldsymbol{1}\{q_{ij(t-1)} > \gamma_j\} \end{array} \right).
\end{equation*}

Let \(z_{ijt}\) denote a vector of valid instruments. For a given \(\gamma_j\), the sample moment conditions are

\begin{equation}
\bar{\boldsymbol g}_n^{(j)}(\boldsymbol{\theta}_j)
=
\frac{1}{n}
\sum_{i=1}^n
z_{ijt}
\left(
\Delta y_{ijt}
-
\boldsymbol{\beta}_j^\prime \Delta \boldsymbol{x}_{ijt}
-
\boldsymbol{\delta}_j^\prime
\boldsymbol{X}_{ijt}^\prime
\boldsymbol{1}_{ijt}(\gamma_j)
\right),
(\#eq:moments)
\end{equation}

where \(\boldsymbol{\theta}_j = (\boldsymbol{\beta}_j^\prime, \boldsymbol{\delta}_j^\prime, \gamma_j)^\prime\). For fixed \(\gamma_j\), the GMM estimator of \((\boldsymbol{\beta}_j, \boldsymbol{\delta}_j)\) is defined as

\begin{equation}
(\hat{\boldsymbol{\beta}}_j(\gamma_j), \hat{\boldsymbol{\delta}}_j(\gamma_j))
=
\arg\min
\bar{\boldsymbol g}_n^{(j)}(\gamma_j)^\prime
\mathbf W_n^{(j)}
\bar{\boldsymbol g}_n^{(j)}(\gamma_j),
(\#eq:gmm)
\end{equation}

where \(\mathbf W_n^{(j)}\) is a positive definite weighting matrix [see, for details, @DiLascio2026]. The threshold parameter \(\gamma_j\) is estimated by minimizing the same objective function over a grid of admissible values. The complete estimation procedure is summarized in Algorithm 1.

Under the regularity conditions discussed in @Seo16, the FD-IV-GMM estimator is asymptotically normal for each level \(j\). In particular,

\begin{equation*}
  \left(
\begin{matrix}
\sqrt{n}\left(
\begin{matrix}
\hat{\boldsymbol{\beta}}_j-\boldsymbol{\beta}_{jn}\\
\hat{\boldsymbol{\delta}}_j-\boldsymbol{\delta}_{j0}
\end{matrix}
\right)\\[2ex]
n^{1/2-\alpha}(\hat{\gamma}_j-\gamma_{j0})
\end{matrix}
\right)
\xrightarrow[n\rightarrow\infty]{d}
\mathcal{N}
\left(
0,
(\boldsymbol{G}_j^\prime
\boldsymbol{\Omega}_j^{-1}
\boldsymbol{G}_j)^{-1}
\right),
(\#eq:asymptotic)
\end{equation*}

where the true value of \(\boldsymbol{\beta}_j\) is fixed at \(\boldsymbol{\beta}_{j0}\) while that of \(\boldsymbol{\delta}_j\) depends on \(n\) such that \(\boldsymbol{\delta}_{j_n}=\boldsymbol{\delta}_{j_0} n^{-\alpha}\) for some \(0 \leq \alpha < 1/2\) and \(\boldsymbol{\delta}_{j_0}\neq 0\), \(\boldsymbol{\Omega}_j\) is finite and positive definite, \(\boldsymbol{G}_j=(\boldsymbol{G}_{\beta_j},\boldsymbol{G}_{\delta_j}(\gamma_{j_0}),\boldsymbol{G}_{\gamma_j}(\gamma_{j_0}))\) is of full rank and consists of

\begin{equation}
  \boldsymbol{G}_{\beta_j}=\left[
\begin{matrix}
-E(z_{ijt_0}\Delta\boldsymbol{x}'_{ijt_0})\\
\vdots\\
-E(z_{ijT}\Delta\boldsymbol{x}'_{ijT})
\end{matrix}\right],\quad
  \boldsymbol{G}_{\delta_j}(\gamma_j)=\left[
\begin{matrix}
-E(z_{ijt_0}\boldsymbol{1}_{ijt_0}(\gamma_j)'\boldsymbol{x}_{ijt_0})\\
\vdots\\
-E(z_{ijT}\boldsymbol{1}_{ijT}(\gamma_j)'\boldsymbol{x}_{ijT})
\end{matrix}\right],
(\#eq:covmat1)
\end{equation}

and

\begin{equation}
\begin{aligned}
&\boldsymbol{G}_{\gamma_j}(\gamma_j)
= \\
&\left[
\begin{matrix}
\{E_{t_0-1} [z_{ijt_0}(\boldsymbol{1}_{ij(t_0-1)},\boldsymbol{x}'_{ij(t_0-1)})|\gamma_j]p_{t_0-1} (\gamma_j)
-
E_{t_0} [z_{ijt_0}(\boldsymbol{1}_{ij(t_0)},\boldsymbol{x}'_{ij(t_0)})|\gamma_j]p_{t_0} (\gamma_j)\}\delta_{0j}
\\
\vdots
\\
\{E_{T-1} [z_{ijT}(\boldsymbol{1}_{ij(T-1)},\boldsymbol{x}'_{ij(T-1)})|\gamma_j]p_{T-1} (\gamma_j)
-
E_{T} [z_{ijT}(\boldsymbol{1}_{ijT},\boldsymbol{x}'_{ijT})|\gamma_j]p_{T} (\gamma_j)\}\delta_{0j}
\end{matrix}
\right],
\end{aligned}(\#eq:covmat2)
\end{equation}

where \(E_t [\cdot \mid \gamma_j]\) denotes the conditional expectation given \(q_{ijt}=\gamma_j\) and \(p_t (\cdot)\) the density of \(q_{ijt}\) assumed continuous and bounded, and \(\boldsymbol{\Omega}_j\) can be obtained as \(\boldsymbol{W}_n^{(j)-1}\). 


## Algorithm 1. Estimation procedure {-}

For each third-way level \( j = 1, \ldots, J \), the estimation proceeds as follows.

1. Compute the first-differenced variables as in Eq. \@ref(eq:fdmodel) and construct the corresponding moment conditions in Eq. \@ref(eq:moments).

2. Define a grid of admissible values for the threshold parameter \(\gamma_j\), based on the trimmed empirical distribution of the transition variable.

3. Initialize the weighting matrix, either as the identity matrix or according to the specification discussed above.

4. **First-step estimation:**  
   For each candidate value of \(\gamma_j\) in the grid, estimate \((\boldsymbol{\beta}_j, \boldsymbol{\delta}_j)\) by minimizing the GMM objective function in Eq. \@ref(eq:gmm).

5. Select the first-step estimate of \(\gamma_j\) as the value that minimizes the GMM objective function.

6. Using the first-step estimates, compute the residuals of the first-differenced model and update the weighting matrix.

7. **Second-step estimation:**  
   Repeat the grid search using the updated weighting matrix and obtain the final estimate of \(\gamma_j\) as the minimizer of the GMM objective function.

8. Compute the final estimates of \((\boldsymbol{\beta}_j, \boldsymbol{\delta}_j)\) at the selected threshold value.

9. Estimate the covariance matrix using Eqs. \@ref(eq:covmat1) and \@ref(eq:covmat2).

## Testing for threshold effects

A bootstrap-based testing procedure for the presence of threshold effects is included in the package. The test is based on the work by @Seoetal19 and is defined by the following system of hypotheses for each \(j\)

\begin{align*}
\left\{
\begin{matrix}
H_0: \boldsymbol\delta_{j}&=0, \, \textrm{for any}\, \gamma_j\in\Gamma_j \\[1.2ex]
H_1: \boldsymbol\delta_{j}&\neq0,\,\, \textrm{for some}\, \gamma_j\in\Gamma_j
\end{matrix}\right.
\end{align*}

where \(\Gamma_j\) is the parameter space for \(\gamma_j\). Let \(\hat{\boldsymbol{\theta}}_j(\gamma_j)\), \(\hat{\boldsymbol{\delta}}_j(\gamma_j)\), \(\hat{\boldsymbol{G}}_{\boldsymbol{\beta}_j}\), \(\hat{\boldsymbol{G}}_{\boldsymbol{\delta}_j}(\gamma_j)\), and \(\hat{\boldsymbol{\Omega}}_j(\hat{\boldsymbol{\theta}}_j(\gamma_j))\) denote the sample analogues of the corresponding population quantities defined in Section 2, evaluated at a given value of \(\gamma_j\).

Using the standard approach based on the supremum statistic
$\sup \boldsymbol{W}_j=\underset{\gamma_j\in\Gamma_j}{\sup}\mathcal{W}_n(\gamma_j)$
where \(\mathcal{W}_n(\gamma_j)=n\hat{\boldsymbol\delta}_j(\gamma_j)'\hat{\boldsymbol{\Sigma}}_{\boldsymbol\delta_j}(\gamma_j)^{-1}\hat{\boldsymbol\delta}_j(\gamma_j)\)
is the standard Wald statistic for each fixed \(\gamma_j \), 
\begin{align*}
\hat{\boldsymbol{\Sigma}}_{\boldsymbol{\delta}_j}(\gamma_j)
= {} & \boldsymbol{R}
\Big[
\Big(
\hat{\boldsymbol{\Omega}}_j(\hat{\boldsymbol{\theta}}_j(\gamma_j))^{-1/2}
(\hat{\boldsymbol{G}}_{\boldsymbol{\beta}_j},
 \hat{\boldsymbol{G}}_{\boldsymbol{\delta}_j}(\hat{\boldsymbol{\theta}}_j(\gamma_j)))
\Big)^{\prime}
\\ & \quad
\Big(
\hat{\boldsymbol{\Omega}}_j(\hat{\boldsymbol{\theta}}_j(\gamma_j))^{-1/2}
(\hat{\boldsymbol{G}}_{\boldsymbol{\beta}_j},
 \hat{\boldsymbol{G}}_{\boldsymbol{\delta}_j}(\hat{\boldsymbol{\theta}}_j(\gamma_j)))
\Big)
\Big]^{-1}
\boldsymbol{R}^{\prime}
\end{align*}
which is a consistent estimator of the asymptotic variance with \(\boldsymbol{R}=(\boldsymbol{0}_{(k_1+1)k_1},\boldsymbol{I}_{k_1+1})\).


# Illustrations

In the subsections below, we propose a case study on fruit bioimpedance and a simulated dataset to illustrate the usage and potential applications of the R package \CRANpkg{PanelTM}. The fruit bioimpedance data are included in the package and consist of a subset of a broader database produced and owned by the Sensing Technologies Laboratory at the Free University of Bozen-Bolzano (Italy)^[<https://sensingtechnologies.groups.unibz.it/>] and analyzed in @DiLascio2026. The data included in the package concern 50 bananas from the same production batch, monitored over 11 days. The bananas were harvested simultaneously and placed on sale together, providing a common production and commercialization context. The recorded variables are weight and bioimpedance measurements at three electrical frequencies, obtained using a portable electrical impedance spectroscopy device called FruitMeter. Bioimpedance quantifies the opposition of biological tissue to an externally applied electrical current [@Grimnes15; @Ward2023]. Since the electrical properties of biological tissues are related to specific quality attributes, and different frequencies interact differently with cell membranes [@Ibba20], measurements at multiple frequencies can provide complementary information on tissue properties. Bioimpedance is therefore a potentially useful tool for food quality assessment, particularly for monitoring fruit ripening and freshness [@Pliquett10; @Swain2025; @Kluza2025]. In the present application, the three frequencies define the third dimension of the panel, allowing us to investigate whether the temporal evolution of bioimpedance and the associated regime changes differ across frequencies. The data can be easily accessed using the `data()` function:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Install and load the package</span></span>
<span><span class='co'>#install.packages("PanelTM")</span></span>
<span><span class='kw'><a href='https://rdrr.io/r/base/library.html'>library</a></span><span class='op'>(</span><span class='va'>PanelTM</span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Access the banana data</span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/data.html'>data</a></span><span class='op'>(</span><span class='va'>banana</span><span class='op'>)</span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>banana</span><span class='op'>)</span></span></code></pre></div>

```
Classes 'data.table' and 'data.frame':	1650 obs. of  5 variables:
 $ i           : num  1 1 1 1 1 1 1 1 1 1 ...
 $ t           : num  1 2 3 4 5 6 7 8 9 10 ...
 $ j           : num  1 1 1 1 1 1 1 1 1 1 ...
 $ bioimpedance: num  17256 18705 21563 23041 23511 ...
 $ weight      : int  213 208 203 196 192 187 183 178 175 170 ...
 - attr(*, ".internal.selfref")=<externalptr> 
```

</div>

In this framework, \(i\) denotes the statistical unit (i.e., a banana from the production batch), \(t\) represents the day of observation, and \(j\) indicates the electrical frequency at which bioimpedance was measured. Specifically, the frequency levels correspond to \(j=1\) for 20 Hz, \(j=2\) for 100 Hz, and \(j=3\) for 500 Hz. The bioimpedance time series for a given frequency level \(j\) exhibit a consistent pattern across statistical units: an initial increasing phase followed by a decreasing trend, indicating the presence of a regime switch. This pattern is clearly shown by a graphical representation of the time series, which can be produced using the graphical tools available in R, such as:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='kw'><a href='https://rdrr.io/r/base/library.html'>library</a></span><span class='op'>(</span><span class='va'><a href='https://ggplot2.tidyverse.org'>ggplot2</a></span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Plot bioimpedance time series for all bananas, </span></span>
<span><span class='co'># separate panels for each electrical frequency (20, 100, and 500 Hz).</span></span>
<span></span>
<span><span class='fu'><a href='https://ggplot2.tidyverse.org/reference/ggplot.html'>ggplot</a></span><span class='op'>(</span></span>
<span>  <span class='va'>banana</span>,</span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/aes.html'>aes</a></span><span class='op'>(</span>x <span class='op'>=</span> <span class='va'>t</span>, y <span class='op'>=</span> <span class='va'>bioimpedance</span>, group <span class='op'>=</span> <span class='va'>i</span><span class='op'>)</span></span>
<span><span class='op'>)</span> <span class='op'>+</span></span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/geom_path.html'>geom_line</a></span><span class='op'>(</span>alpha <span class='op'>=</span> <span class='fl'>0.5</span>, linewidth <span class='op'>=</span> <span class='fl'>0.5</span>, colour <span class='op'>=</span> <span class='st'>"steelblue"</span><span class='op'>)</span> <span class='op'>+</span></span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/facet_wrap.html'>facet_wrap</a></span><span class='op'>(</span><span class='op'>~</span> <span class='va'>j</span>, ncol <span class='op'>=</span> <span class='fl'>1</span>, scales <span class='op'>=</span> <span class='st'>"free_y"</span>,</span>
<span>             labeller <span class='op'>=</span> <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/labeller.html'>labeller</a></span><span class='op'>(</span></span>
<span>               j <span class='op'>=</span> <span class='fu'><a href='https://rdrr.io/r/base/c.html'>c</a></span><span class='op'>(</span><span class='st'>"1"</span> <span class='op'>=</span> <span class='st'>"20 Hz"</span>, <span class='st'>"2"</span> <span class='op'>=</span> <span class='st'>"100 Hz"</span>, <span class='st'>"3"</span> <span class='op'>=</span> <span class='st'>"500 Hz"</span><span class='op'>)</span></span>
<span>             <span class='op'>)</span><span class='op'>)</span> <span class='op'>+</span></span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/scale_continuous.html'>scale_x_continuous</a></span><span class='op'>(</span>breaks <span class='op'>=</span> <span class='fu'><a href='https://rdrr.io/r/base/sort.html'>sort</a></span><span class='op'>(</span><span class='fu'><a href='https://rdrr.io/r/base/unique.html'>unique</a></span><span class='op'>(</span><span class='va'>banana</span><span class='op'>$</span><span class='va'>t</span><span class='op'>)</span><span class='op'>)</span><span class='op'>)</span> <span class='op'>+</span></span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/labs.html'>labs</a></span><span class='op'>(</span></span>
<span>    x <span class='op'>=</span> <span class='st'>"Time (days)"</span>,</span>
<span>    y <span class='op'>=</span> <span class='st'>"Bioimpedance"</span></span>
<span>  <span class='op'>)</span> <span class='op'>+</span></span>
<span>  <span class='fu'><a href='https://ggplot2.tidyverse.org/reference/ggtheme.html'>theme_minimal</a></span><span class='op'>(</span>base_size <span class='op'>=</span> <span class='fl'>12</span><span class='op'>)</span></span></code></pre></div>
<img src="PanelTM_files/figure-html5/banana descriptive-1.png" alt="" width="624" />

</div>


## Estimating two-way and three-way panel models

The package \CRANpkg{PanelTM} provides two primary functions: `ptm2` and `ptm3`, which are designed to specify and estimate two-way and three-way panel models, respectively. These functions differ in terms of input requirements: `ptm2` expects the user to input the variables as separate matrices, while `ptm3` requires a single `data.frame` containing all relevant variables, with their roles in the model specified explicitly. These different input formats reflect the data structures targeted by the two functions: the matrix-based interface of `ptm2` provides a direct representation of the standard $N \times T$ two-way panel structure, whereas the `data.frame` interface of `ptm3` is more flexible for representing three-way panel data and facilitates the identification of the individual, time, and third-way indexes. Moreover, the matrix-based interface of `ptm2` ensures consistency with the corresponding implementation in the Stata `xthenreg` command. Nevertheless, users who prefer working with data frames can also use `ptm3` to estimate a two-way model by treating the third dimension as degenerate ($J = 1$).

Both functions offer the same set of options and features for model specification. The variables to be specified are listed in Table \@ref(tab:input-var) and include the dependent variable, the threshold variable, and the regressors, with a distinction between exogenous and endogenous variables. If the threshold variable is not specified, the first lag of the dependent variable is used by default. If no regressors are provided, the model will include only a constant term. If both exogenous and endogenous regressors are specified, the functions always arrange the regressors in the output by placing the exogenous variables first, followed by the endogenous variables. Within each group, the variables retain the same order as specified by the user in the input. As a result, the interpretation of the estimated coefficients should always consider this predefined structure. An optional set of additional instrumental variables can also be included through the `IV` or `nameIV` option, along with lags of the regressors and the dependent variable that are included by default.

<div class="layout-chunk" data-layout="l-body">

Table: (\#tab:input-var)List of input variables of functions `ptm2` and `ptm3`.

|Variable       |ptm2  |ptm3      |
|:--------------|:-----|:---------|
|y              |Y     |nameY     |
|q              |TV    |nameTV    |
|x (exogenous)  |Xexo  |nameXexo  |
|x (endogenous) |Xendo |nameXendo |
|z              |IV    |nameIV    |

</div>


The remaining options in the two functions allow the analyst to tailor the estimation procedure according to their preferences. Specifically, the arguments `trimrate`, `ngrid`, and `h0` are related to the grid search algorithm, setting the trimming rate and the number of grid points used to estimate the threshold, and the parameter for Silverman’s rule of thumb in kernel estimation, respectively. The option `Iweight` specifies the weight matrix, where `TRUE` corresponds to the identity matrix and `FALSE` follows the specification provided in Box I of @Seo16. Finally, setting `test.lin = TRUE` performs the test for threshold effects using `B` bootstrap replications. Note that the method requires a longitudinal dimension greater than or equal to six: four lags of the dependent and independent variables are used as instruments, and two more are necessary to identify the regime switch (i.e., one per regime). 

As an example, focusing on a single electrical frequency level \(j\), a simple two-way panel model for bioimpedance is:

\begin{equation*}
    y_{it} = \boldsymbol{\phi}_{1} \, \boldsymbol{1}\left\{ y_{i{t-1}} \leq \gamma \right\} + \boldsymbol{\phi}_{2} \, \boldsymbol{1}\left\{ y_{i{t-1}} > \gamma \right\} + \varepsilon_{it},
\end{equation*}

which can be specified and estimated as follows:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Select a j value</span></span>
<span><span class='va'>data_j</span> <span class='op'>&lt;-</span> <span class='va'>banana</span><span class='op'>[</span><span class='fu'><a href='https://rdrr.io/r/base/which.html'>which</a></span><span class='op'>(</span><span class='va'>banana</span><span class='op'>$</span><span class='va'>j</span><span class='op'>==</span><span class='fl'>1</span><span class='op'>)</span>,<span class='op'>]</span></span>
<span> </span>
<span><span class='co'># Prepare input matrix Y for ptm2</span></span>
<span><span class='va'>bioimpedance</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/matrix.html'>matrix</a></span><span class='op'>(</span><span class='va'>data_j</span><span class='op'>$</span><span class='va'>bioimpedance</span>, ncol<span class='op'>=</span><span class='fu'><a href='https://rdrr.io/r/base/length.html'>length</a></span><span class='op'>(</span><span class='fu'><a href='https://rdrr.io/r/base/unique.html'>unique</a></span><span class='op'>(</span><span class='va'>data_j</span><span class='op'>$</span><span class='va'>t</span><span class='op'>)</span><span class='op'>)</span>, </span>
<span>    byrow<span class='op'>=</span><span class='cn'>TRUE</span><span class='op'>)</span></span>
<span>    </span>
<span><span class='co'># Estimation</span></span>
<span><span class='va'>res_m1</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm2.html'>ptm2</a></span><span class='op'>(</span>Y<span class='op'>=</span><span class='va'>bioimpedance</span><span class='op'>)</span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>res_m1</span><span class='op'>)</span></span></code></pre></div>

```
Formal class 'ptm2' [package "PanelTM"] with 5 slots
  ..@ threshold : Named num [1:2] 16837 0
  .. ..- attr(*, "names")= chr [1:2] "est.coef" "p.val"
  ..@ estimates : num [1, 1:2] 3806 0
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : chr "delta.c"
  .. .. ..$ : chr [1:2] "est.coef" "p.val"
  ..@ cov.      : num [1:2, 1:2] 1358 776 776 980
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : chr [1:2] "delta.c" "threshold"
  .. .. ..$ : chr [1:2] "delta.c" "threshold"
  ..@ residuals.: num [1:45, 1:50] 2858 1479 1479 470 470 ...
  ..@ test.lin. :List of 3
  .. ..$ method: chr "parametric bootstrap-based linearity test"
  .. ..$ B     : num 1000
  .. ..$ p.val : num 1
```

</div>

The output of the `ptm2` function comprises five elements: `threshold`, `estimates`, `cov.`, `residuals.`, and `test.lin.`. The first two components provide the estimated values of the threshold parameter \(\gamma\) and of the model parameters, which in this case consist solely of \(\delta_{I}\). For each estimate, the associated \(p\)-value, computed using the corresponding \(z\)-score, is also reported. The `cov.` element returns the estimated covariance matrix, computed using the matrices defined in Eqs. \@ref(eq:covmat1) and \@ref(eq:covmat2), while `residuals.` contains the first-differenced residuals $\Delta \epsilon_{it}$. Finally, the `test.lin.` slot provides the number of bootstrap replications and the resulting p-value for the threshold effect test. For a more concise and structured overview of the main estimation results, the `show()` method can be applied to the fitted object:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Main results</span></span>
<span><span class='fu'><a href='https://rdrr.io/r/methods/show.html'>show</a></span><span class='op'>(</span><span class='va'>res_m1</span><span class='op'>)</span></span></code></pre></div>

```
 Main output of the function ptm2 
 -------------------------------------------------------------------------- 
 Estimated threshold and p-value: 
est.coef    p.val 
16837.18     0.00 
 -------------------------------------------------------------------------- 
 Estimated coefficients and p-values: 
        est.coef p.val
delta.c 3805.978     0
 -------------------------------------------------------------------------- 
 Covariance matrix: 
            delta.c threshold
delta.c   1357.9379  776.3741
threshold  776.3741  980.3358
 -------------------------------------------------------------------------- 
 Linearity test: 
 Method: parametric bootstrap-based linearity test 
 Bootstrap replications: 1000 
 p-value: 1 
 -------------------------------------------------------------------------- 
```

</div>


In this example, the bootstrap test yields a p-value equal to one, implying that the null hypothesis of linearity cannot be rejected. However, this result is not interpreted in substantive terms. The panel used for illustration is characterized by a very short time dimension ($T = 11$), a setting in which bootstrap-based tests for threshold effects are known to have limited power. As a consequence, the test may fail to detect existing regime changes, and p-values close to one should not be taken as evidence against threshold-type nonlinearities. For this reason, the threshold test is reported here solely for illustrative purposes, but should not be interpreted as evidence against the presence of a regime switch, which is estimated to occur at the threshold value \(\hat{\gamma} = 16717\) of the lagged dependent variable \(y_{t-1}\). Furthermore, both \(\gamma\) and \(\delta_I\) are found to be statistically significant, with p-values below 0.001.

Additional variables may be incorporated into the model. For instance, the weight of the banana could be introduced as an endogenous regressor. In such a case, the corresponding model specification would be:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Prepare input matrix X for ptm2</span></span>
<span><span class='va'>weight</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/matrix.html'>matrix</a></span><span class='op'>(</span><span class='va'>data_j</span><span class='op'>$</span><span class='va'>weight</span>, ncol<span class='op'>=</span><span class='fu'><a href='https://rdrr.io/r/base/length.html'>length</a></span><span class='op'>(</span><span class='fu'><a href='https://rdrr.io/r/base/unique.html'>unique</a></span><span class='op'>(</span><span class='va'>data_j</span><span class='op'>$</span><span class='va'>t</span><span class='op'>)</span><span class='op'>)</span>, byrow<span class='op'>=</span><span class='cn'>TRUE</span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Estimation</span></span>
<span><span class='va'>res_m2</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm2.html'>ptm2</a></span><span class='op'>(</span>Y<span class='op'>=</span><span class='va'>bioimpedance</span>, Xendo<span class='op'>=</span><span class='va'>weight</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/methods/show.html'>show</a></span><span class='op'>(</span><span class='va'>res_m2</span><span class='op'>)</span></span></code></pre></div>

```
 Main output of the function ptm2 
 -------------------------------------------------------------------------- 
 Estimated threshold and p-value: 
est.coef    p.val 
17797.51     0.78 
 -------------------------------------------------------------------------- 
 Estimated coefficients and p-values: 
           est.coef p.val
beta.X1    95.03142  0.88
delta.c  5426.32247  0.73
delta.X1   23.24755  0.31
 -------------------------------------------------------------------------- 
 Covariance matrix: 
                beta.X1       delta.c    delta.X1  threshold
beta.X1      422805.600  -8055910.700   -9399.277  -25664206
delta.c    -8055910.700 242623500.173    9698.335   26657748
delta.X1      -9399.277      9698.335     533.477    1455501
threshold -25664205.689  26657747.553 1455500.617 3974212182
 -------------------------------------------------------------------------- 
 Linearity test: 
 Method: parametric bootstrap-based linearity test 
 Bootstrap replications: 1000 
 p-value: 1 
 -------------------------------------------------------------------------- 
```

</div>


In this case, the estimated threshold value \(\hat{\gamma} = 17797.51\) aligns with the estimate obtained under the previous model specification. However, none of the estimated parameters is statistically significant (p-values: 0.78 for the threshold, 0.88 for \(\beta_{X}\), 0.73 for \(\delta_c\), and 0.31 for \(\delta_I\)).

As an alternative to analyzing each of the three electrical frequencies separately, the `ptm3` function allows for joint estimation across all frequency levels within a unified model specification. The following application illustrates the use of `ptm3` to estimate a model with a constant as the sole regressor and a model with an endogenous regressor. The output and results are consistent with those obtained using the `ptm2` function for individual frequency levels. In the example below, the `test.lin` option is disabled to reduce computational time; however, this option remains available and, when enabled, performs the linearity test independently for each value of \(j\).

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Model with a constant as the only regressor</span></span>
<span><span class='va'>res_m3</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm3.html'>ptm3</a></span><span class='op'>(</span>data.<span class='op'>=</span><span class='va'>banana</span>, nameI<span class='op'>=</span><span class='st'>"i"</span>, nameT<span class='op'>=</span><span class='st'>"t"</span>, nameJ<span class='op'>=</span><span class='st'>"j"</span>, </span>
<span>    nameY<span class='op'>=</span><span class='st'>"bioimpedance"</span>, test.lin<span class='op'>=</span><span class='cn'>FALSE</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>res_m3</span><span class='op'>)</span></span></code></pre></div>

```
Formal class 'ptm3' [package "PanelTM"] with 5 slots
  ..@ threshold : num [1:3, 1:3] 1 2 3 16837 16444 ...
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : NULL
  .. .. ..$ : chr [1:3] "j" "coef" "p.val"
  ..@ param     : num [1:3, 1:3] 1 2 3 3806 4969 ...
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : NULL
  .. .. ..$ : chr [1:3] "j" "delta.c" "p.val"
  ..@ cov.      : num [1:2, 1:2, 1:3] 1358 776 776 980 648 ...
  ..@ residuals.:List of 3
  .. ..$ : num [1:45, 1:50] 2858 1479 1479 470 470 ...
  .. ..$ : num [1:45, 1:50] 2675 1390 1390 464 464 ...
  .. ..$ : num [1:45, 1:50] 2000 946 946 290 290 ...
  ..@ test.lin. : list()
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='fu'><a href='https://rdrr.io/r/methods/show.html'>show</a></span><span class='op'>(</span><span class='va'>res_m3</span><span class='op'>)</span></span></code></pre></div>

```
 Main output of the function ptm3 
 -------------------------------------------------------------------------- 
 Estimated thresholds and p-values: 
     j     coef p.val
[1,] 1 16837.18     0
[2,] 2 16443.76     0
[3,] 3 13837.67     0
 -------------------------------------------------------------------------- 
 Estimated coefficients and p-values: 
     j  delta.c p.val
[1,] 1 3805.978     0
[2,] 2 4969.030     0
[3,] 3 7541.061     0
 -------------------------------------------------------------------------- 
 Covariance matrices: 
, , 1

          [,1]     [,2]
[1,] 1357.9379 776.3741
[2,]  776.3741 980.3358

, , 2

          [,1]       [,2]
[1,] 648.05794   74.66278
[2,]  74.66278 1096.44146

, , 3

          [,1]      [,2]
[1,]  9310.613 -2521.359
[2,] -2521.359  3559.220

 -------------------------------------------------------------------------- 
 -------------------------------------------------------------------------- 
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Model with the weight of the banana as endogenous regressor</span></span>
<span></span>
<span><span class='va'>res_m4</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm3.html'>ptm3</a></span><span class='op'>(</span>data.<span class='op'>=</span><span class='va'>banana</span>, nameI<span class='op'>=</span><span class='st'>"i"</span>, nameT<span class='op'>=</span><span class='st'>"t"</span>, nameJ<span class='op'>=</span><span class='st'>"j"</span>,</span>
<span>    nameY<span class='op'>=</span><span class='st'>"bioimpedance"</span>, nameXendo<span class='op'>=</span><span class='st'>"weight"</span>, test.lin<span class='op'>=</span><span class='cn'>FALSE</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/methods/show.html'>show</a></span><span class='op'>(</span><span class='va'>res_m4</span><span class='op'>)</span></span></code></pre></div>

```
 Main output of the function ptm3 
 -------------------------------------------------------------------------- 
 Estimated thresholds and p-values: 
     j     coef p.val
[1,] 1 17797.51  0.78
[2,] 2 17762.85  0.43
[3,] 3 14463.02  0.66
 -------------------------------------------------------------------------- 
 Estimated coefficients and p-values: 
     j beta.X1.est.coef beta.X1.p.val delta.c.est.coef delta.c.p.val
[1,] 1         95.03142          0.88         5426.322          0.73
[2,] 2        115.38563          0.79        11034.293          0.24
[3,] 3        141.62168          0.61        16144.714          0.10
     delta.X1.est.coef delta.X1.p.val
[1,]          23.24755           0.31
[2,]         -21.89214           0.78
[3,]         -69.31140           0.32
 -------------------------------------------------------------------------- 
 Covariance matrices: 
, , 1

              [,1]          [,2]        [,3]       [,4]
[1,]    422805.600  -8055910.700   -9399.277  -25664206
[2,]  -8055910.700 242623500.173    9698.335   26657748
[3,]     -9399.277      9698.335     533.477    1455501
[4,] -25664205.689  26657747.553 1455500.617 3974212182

, , 2

            [,1]         [,2]         [,3]      [,4]
[1,]   189299.88 -3705244.643   -15062.306   4301323
[2,] -3705244.64 89539773.726     8389.482  -2401831
[3,]   -15062.31     8389.482     6205.378  -1772026
[4,]  4301322.61 -2401831.460 -1772025.882 506035686

, , 3

           [,1]        [,2]         [,3]       [,4]
[1,]   76162.70   -433163.9   -19213.727    9202090
[2,] -433163.88  95250362.2   127792.448  -61220276
[3,]  -19213.73    127792.4     4858.619   -2326864
[4,] 9202089.58 -61220275.5 -2326864.306 1114423896

 -------------------------------------------------------------------------- 
 -------------------------------------------------------------------------- 
```

</div>


## Identifying change points

Once the threshold \(\gamma_j\) has been estimated, the `cpoint` function can be used to identify the time at which each series \((i,j)\) switches regime. This function implements the change point identification criterion in @DiLascio2026 and is designed for models in which the threshold variable is given by \(q_{ijt}=y_{ij(t-1)}\). When the lower regime occurs at the beginning of the time series, the change point is computed as

\begin{equation*}
\widehat{\textrm{CP}}_{ij}
=
\underset{t \in \{1,\dots,T\}}{\arg\min}
\left\{
\boldsymbol{1}(q_{ijt} > \hat{\gamma}_j)
\right\}.
\end{equation*}

Conversely, when the upper regime occurs at the beginning of the time series, the function uses

\begin{equation*}
\widehat{\textrm{CP}}_{ij}
=
\underset{t \in \{1,\dots,T\}}{\arg\min}
\left\{
\boldsymbol{1}(q_{ijt} < \hat{\gamma}_j)
\right\}.
\end{equation*}

Since a time series may cross the estimated threshold more than once, `cpoint` identifies the time \(t\) after which the longest uninterrupted sequence of observations within the lower or upper regime begins. 

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Apply cpoint to the two-way panel using the estimated threshold from the</span></span>
<span><span class='co'># model with a constant only (res_m1)</span></span>
<span><span class='va'>cp_m1</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/cpoint.html'>cpoint</a></span><span class='op'>(</span>data.<span class='op'>=</span><span class='va'>data_j</span>, nameI<span class='op'>=</span><span class='st'>"i"</span>, nameT<span class='op'>=</span><span class='st'>"t"</span>, nameJ<span class='op'>=</span><span class='st'>"j"</span>,</span>
<span>    nameY<span class='op'>=</span><span class='st'>"bioimpedance"</span>, thresholds<span class='op'>=</span><span class='va'>res_m1</span><span class='op'>@</span><span class='st'>"threshold"</span><span class='op'>[[</span><span class='fl'>1</span><span class='op'>]</span><span class='op'>]</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>cp_m1</span><span class='op'>)</span></span></code></pre></div>

```
Formal class 'cpoint' [package "PanelTM"] with 1 slot
  ..@ CP:'data.frame':	50 obs. of  2 variables:
  .. ..$ i    : num [1:50] 1 2 3 4 5 6 7 8 9 10 ...
  .. ..$ CP_j1: num [1:50] 8 8 8 8 8 8 7 7 8 9 ...
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='fu'><a href='https://rdrr.io/r/base/summary.html'>summary</a></span><span class='op'>(</span><span class='va'>cp_m1</span><span class='op'>@</span><span class='va'>CP</span><span class='op'>[</span>,<span class='fl'>2</span><span class='op'>]</span><span class='op'>)</span></span></code></pre></div>

```
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
  6.000   7.000   8.000   7.872   8.000   9.000       3 
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Apply cpoint to the three-way panel using the estimated threshold from the </span></span>
<span><span class='co'># model with a constant only (res_m3) </span></span>
<span></span>
<span><span class='va'>cp_m3</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/cpoint.html'>cpoint</a></span><span class='op'>(</span>data.<span class='op'>=</span><span class='va'>banana</span>, nameI<span class='op'>=</span><span class='st'>"i"</span>, nameT<span class='op'>=</span><span class='st'>"t"</span>, nameJ<span class='op'>=</span><span class='st'>"j"</span>,</span>
<span> nameY<span class='op'>=</span><span class='st'>"bioimpedance"</span>,</span>
<span> thresholds<span class='op'>=</span><span class='va'>res_m3</span><span class='op'>@</span><span class='st'>"threshold"</span><span class='op'>[</span>,<span class='fl'>2</span><span class='op'>]</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>cp_m3</span><span class='op'>)</span></span></code></pre></div>

```
Formal class 'cpoint' [package "PanelTM"] with 1 slot
  ..@ CP:'data.frame':	50 obs. of  4 variables:
  .. ..$ i    : num [1:50] 1 2 3 4 5 6 7 8 9 10 ...
  .. ..$ CP_j1: num [1:50] 8 8 8 8 8 8 7 7 8 9 ...
  .. ..$ CP_j2: num [1:50] 8 8 8 8 8 8 7 7 8 9 ...
  .. ..$ CP_j3: num [1:50] 8 8 8 9 8 9 7 8 9 9 ...
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='fu'><a href='https://rdrr.io/r/base/summary.html'>summary</a></span><span class='op'>(</span><span class='va'>cp_m3</span><span class='op'>@</span><span class='va'>CP</span><span class='op'>[</span>,<span class='fl'>2</span><span class='op'>:</span><span class='fl'>4</span><span class='op'>]</span><span class='op'>)</span></span></code></pre></div>

```
     CP_j1           CP_j2           CP_j3      
 Min.   :6.000   Min.   :6.000   Min.   :6.000  
 1st Qu.:7.000   1st Qu.:7.000   1st Qu.:7.000  
 Median :8.000   Median :8.000   Median :8.000  
 Mean   :7.872   Mean   :7.854   Mean   :8.045  
 3rd Qu.:8.000   3rd Qu.:8.250   3rd Qu.:9.000  
 Max.   :9.000   Max.   :9.000   Max.   :9.000  
 NA's   :3       NA's   :2       NA's   :6      
```

</div>


It is important to note that the `cpoint` function returns `NA` values when the statistical unit does not have any observation above (or below) the estimated threshold \(\hat{\gamma}\), or in cases where, due to the presence of multiple regime switches, a unique time point cannot be identified after which the threshold variable remains consistently above (or below) \(\hat{\gamma}\) for a longer duration. In our example, we find that the change point is on average at time $t=8$.


## Generating random data 

The \CRANpkg{PanelTM} package also provides functionality for simulating data from two- or three-way panel structures where the threshold variable is given by \(q_{ijt} = y_{ij(t-1)}\) through the `simptm` function. For each level \(j\) of the third dimension, the function simulates data that exhibit two distinct regimes separated by a change point occurring at a pre-specified time \(\textrm{CP}_j\), with the transition governed by a regime-specific threshold value \(\gamma_j\). The model allows for the inclusion of a constant term and (optionally) one exogenous time-varying regressor. Specifically, the data are generated from the following model:

\begin{equation*}
y_{ijt} = 
\begin{cases}
\phi_{1j}^{(1)} + \phi_{1j}^{(2)} x_{ijt} + \sigma \varepsilon_{ijt}, & \text{if } y_{ij(t-1)} \leq \gamma_j, \quad t \leq \textrm{CP}_j,\\
\phi_{2j}^{(1)} + \phi_{2j}^{(2)} x_{ijt} + \sigma \varepsilon_{ijt}, & \text{if } y_{ij(t-1)} > \gamma_j, \quad t > \textrm{CP}_j,
\end{cases}
\end{equation*}

where:

- \(i = 1, \dots, n\) represents statistical units;
- \(t = 1, \dots, T\) indicates the time periods;
- \(j = 1, \dots, J\) indexes the level of the third dimension;
- \(x_{ijt}\) denotes the value of the exogenous regressor for individual \(i\), level \(j\), and time \(t\), simulated according to an AR(1) process:

  $$
  x_{ijt} = \rho_j x_{ij(t-1)} + \eta_{ijt},
  $$
  where \(\rho_j\) is the autoregressive coefficient for level \(j\) and \(\eta_{ijt}\) is drawn from a white noise process with zero mean and constant variance;
  
- \(\varepsilon_{ijt}\) are drawn from Gaussian white noise;
- \(\sigma\) is a user-defined scaling constant.

The function returns a list of \(B\) independently simulated datasets, each structured as a balanced panel. 

For instance, suppose that we generate 50 datasets, each consisting of 20 individuals observed over 15 time periods, according to the following two-way panel model:
\begin{equation*}
    y_{it} = (-0.7-0.5x_{it})\boldsymbol{1}(y_{it-1} \leq 0) + (1.8+0.8x_{it})\boldsymbol{1}(y_{it-1} > 0) + \varepsilon_{it},
\end{equation*}
where the regime switch occurs at time \(t=12\), \(x_{it}\) follows an autoregressive process with parameter 0.2, and \(\varepsilon_{it}\) is a random error with unit variance. These data can be simulated using the following lines of code:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='va'>sims</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/simptm.html'>simptm</a></span><span class='op'>(</span>n<span class='op'>=</span><span class='fl'>20</span>, T.<span class='op'>=</span><span class='fl'>15</span>, J<span class='op'>=</span><span class='fl'>1</span>, CP<span class='op'>=</span><span class='fl'>12</span>, gamma<span class='op'>=</span><span class='fu'><a href='https://rdrr.io/r/base/c.html'>c</a></span><span class='op'>(</span><span class='fl'>0</span><span class='op'>)</span>,</span>
<span>    phi_c<span class='op'>=</span><span class='fu'><a href='https://rdrr.io/r/base/matrix.html'>matrix</a></span><span class='op'>(</span><span class='fu'><a href='https://rdrr.io/r/base/c.html'>c</a></span><span class='op'>(</span><span class='op'>-</span><span class='fl'>0.7</span>,<span class='fl'>1.8</span><span class='op'>)</span>, nrow<span class='op'>=</span><span class='fl'>1</span>, byrow<span class='op'>=</span><span class='cn'>TRUE</span><span class='op'>)</span>,</span>
<span>    phi_X<span class='op'>=</span><span class='fu'><a href='https://rdrr.io/r/base/matrix.html'>matrix</a></span><span class='op'>(</span><span class='fu'><a href='https://rdrr.io/r/base/c.html'>c</a></span><span class='op'>(</span><span class='op'>-</span><span class='fl'>0.5</span>,<span class='fl'>0.8</span><span class='op'>)</span>, nrow<span class='op'>=</span><span class='fl'>1</span>, byrow<span class='op'>=</span><span class='cn'>TRUE</span><span class='op'>)</span>,</span>
<span>    sigmau<span class='op'>=</span><span class='fl'>1</span>, parAR<span class='op'>=</span><span class='fl'>0.2</span>, B<span class='op'>=</span><span class='fl'>50</span>, seedstart<span class='op'>=</span><span class='fl'>1</span><span class='op'>)</span></span></code></pre></div>

</div>

The simulated data can be fitted using either the `ptm2` or `ptm3` function. In fact, estimating a `ptm3` model in which the column \(j\) contains a single unique value is equivalent to fitting a `ptm2` model. To illustrate this, we use the `ptm3` function to estimate the following model on each simulated dataset:
\begin{equation*}
    y_{it} = (1, \boldsymbol{x}^\prime_{it}) \boldsymbol{\phi}_{1} \, \boldsymbol{1}\left\{ y_{it-1} \leq \gamma \right\} + (1, \boldsymbol{x}^\prime_{it}) \boldsymbol{\phi}_{2} \, \boldsymbol{1}\left\{ y_{it-1} > \gamma \right\} + \varepsilon_{it},
\end{equation*}
    
<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Estimate the two-way panel threshold model on the first simulated dataset</span></span>
<span><span class='va'>estimates1</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm3.html'>ptm3</a></span><span class='op'>(</span><span class='va'>sims</span><span class='op'>@</span><span class='va'>simulation</span><span class='op'>[[</span><span class='fl'>1</span><span class='op'>]</span><span class='op'>]</span>, nameI<span class='op'>=</span><span class='st'>"i"</span>, nameT<span class='op'>=</span><span class='st'>"t"</span>, nameJ<span class='op'>=</span><span class='st'>"j"</span>,</span>
<span>    nameY<span class='op'>=</span><span class='st'>"Y"</span>, nameXexo<span class='op'>=</span><span class='st'>"X1"</span>, test.lin<span class='op'>=</span><span class='cn'>FALSE</span><span class='op'>)</span></span>
<span></span>
<span><span class='fu'><a href='https://rdrr.io/r/methods/show.html'>show</a></span><span class='op'>(</span><span class='va'>estimates1</span><span class='op'>)</span></span></code></pre></div>

```
 Main output of the function ptm3 
 -------------------------------------------------------------------------- 
 Estimated thresholds and p-values: 
     j       coef p.val
[1,] 1 -0.1722433  0.89
 -------------------------------------------------------------------------- 
 Estimated coefficients and p-values: 
     j beta.X1.est.coef beta.X1.p.val delta.c.est.coef delta.c.p.val
[1,] 1        -1.389501          0.07        0.7910263          0.77
     delta.X1.est.coef delta.X1.p.val
[1,]          2.162975           0.02
 -------------------------------------------------------------------------- 
 Covariance matrices: 
, , 1

            [,1]        [,2]        [,3]        [,4]
[1,]  0.57937776 -0.88761343  0.06385029 -0.57258159
[2,] -0.88761343  7.36819968 -0.62981079  0.01055486
[3,]  0.06385029 -0.62981079  0.81654525 -0.65348766
[4,] -0.57258159  0.01055486 -0.65348766  1.65466550

 -------------------------------------------------------------------------- 
 -------------------------------------------------------------------------- 
```

</div>


To expedite computation across all datasets, the `lapply()` function can be used to apply `ptm3` to each simulated dataset contained in the output list of `sims`:

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Estimation</span></span>
<span><span class='va'>estimates_list</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/lapply.html'>lapply</a></span><span class='op'>(</span><span class='va'>sims</span><span class='op'>@</span><span class='va'>simulation</span>, <span class='kw'>function</span><span class='op'>(</span><span class='va'>data</span><span class='op'>)</span><span class='op'>{</span><span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/ptm3.html'>ptm3</a></span><span class='op'>(</span><span class='va'>data</span>, nameI <span class='op'>=</span> <span class='st'>"i"</span>,</span>
<span>    nameT <span class='op'>=</span> <span class='st'>"t"</span>, nameJ <span class='op'>=</span> <span class='st'>"j"</span>, nameY <span class='op'>=</span> <span class='st'>"Y"</span>, nameXexo <span class='op'>=</span> <span class='st'>"X1"</span>, test.lin<span class='op'>=</span> <span class='cn'>FALSE</span><span class='op'>)</span><span class='op'>}</span><span class='op'>)</span></span>
<span>    </span>
<span><span class='co'># Check the results (e.g., on the first dataset)</span></span>
<span><span class='fu'><a href='https://rdrr.io/r/utils/str.html'>str</a></span><span class='op'>(</span><span class='va'>estimates_list</span><span class='op'>[[</span><span class='fl'>1</span><span class='op'>]</span><span class='op'>]</span><span class='op'>)</span></span></code></pre></div>

```
Formal class 'ptm3' [package "PanelTM"] with 5 slots
  ..@ threshold : num [1, 1:3] 1 -0.172 0.893
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : NULL
  .. .. ..$ : chr [1:3] "j" "coef" "p.val"
  ..@ param     : num [1, 1:7] 1 -1.3895 0.0679 0.791 0.7707 ...
  .. ..- attr(*, "dimnames")=List of 2
  .. .. ..$ : NULL
  .. .. ..$ : chr [1:7] "j" "beta.X1.est.coef" "beta.X1.p.val" "delta.c.est.coef" ...
  ..@ cov.      : num [1:4, 1:4, 1] 0.5794 -0.8876 0.0639 -0.5726 -0.8876 ...
  ..@ residuals.:List of 1
  .. ..$ : num [1:117, 1:20] 0.522 0.522 0.522 -1.371 -1.371 ...
  ..@ test.lin. : list()
```

</div>


## Computing performance measures

The estimation performance on simulated datasets can be assessed using the `perfm` function. Given the true parameter values and the corresponding estimates obtained across simulated datasets, `perfm` computes four performance measures: non-relative bias (`nrb`), relative bias (`rb`), root mean squared error (`rmse`), and relative root mean squared error (`rrmse`). These measures provide complementary information on estimation accuracy, allowing users to assess systematic deviations from the true parameter values and the overall estimation error across replications.

The following code illustrates the application of `perfm` to three parameters of the first-differenced model, namely \(\beta\), \(\delta_I\), and \(\delta_X\), using the 50 datasets simulated in the previous subsection. Specifically, the example illustrates how to assess the estimator's ability to recover the true parameters of the first-differenced model, by comparing the parameters specified in `simptm` when generating the data with the corresponding estimates obtained using `ptm3` across the 50 replications.

<div class="layout-chunk" data-layout="l-body">
<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Collect the 50 estimated values of beta (the coefficient of the exogenous </span></span>
<span><span class='co'># regressor in the lower regime) into a vector</span></span>
<span></span>
<span><span class='va'>betaX1_estimates</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/lapply.html'>sapply</a></span><span class='op'>(</span><span class='va'>estimates_list</span>, <span class='kw'>function</span><span class='op'>(</span><span class='va'>est</span><span class='op'>)</span> <span class='va'>est</span><span class='op'>@</span><span class='va'>param</span><span class='op'>[</span>,<span class='fl'>2</span><span class='op'>]</span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Compute performance measures </span></span>
<span><span class='va'>pm1</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/perfm.html'>perfm</a></span><span class='op'>(</span>truepar <span class='op'>=</span> <span class='op'>-</span><span class='fl'>0.5</span>, estpar <span class='op'>=</span> <span class='va'>betaX1_estimates</span><span class='op'>)</span></span>
<span><span class='va'>pm1</span></span></code></pre></div>

```
An object of class "perfm"
Slot "trueval":
[1] -0.5

Slot "rb":
[1] -0.1494372

Slot "nrb":
[1] 0.07471858

Slot "rrmse":
[1] 2.085514

Slot "rmse":
[1] 1.042757
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Collect the 50 estimated values of delta.c (the difference between the</span></span>
<span><span class='co'># constants of the model) into a vector</span></span>
<span><span class='va'>delta_c_estimates</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/lapply.html'>sapply</a></span><span class='op'>(</span><span class='va'>estimates_list</span>, <span class='kw'>function</span><span class='op'>(</span><span class='va'>est</span><span class='op'>)</span> <span class='va'>est</span><span class='op'>@</span><span class='va'>param</span><span class='op'>[</span>,<span class='fl'>4</span><span class='op'>]</span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Compute performance measures </span></span>
<span><span class='va'>pm2</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/perfm.html'>perfm</a></span><span class='op'>(</span>truepar <span class='op'>=</span> <span class='fl'>1.8</span> <span class='op'>+</span> <span class='fl'>0.7</span>, estpar <span class='op'>=</span> <span class='va'>delta_c_estimates</span><span class='op'>)</span></span>
<span><span class='va'>pm2</span></span></code></pre></div>

```
An object of class "perfm"
Slot "trueval":
[1] 2.5

Slot "rb":
[1] -1.801049

Slot "nrb":
[1] -4.502623

Slot "rrmse":
[1] 1.944078

Slot "rmse":
[1] 4.860196
```

<div class="sourceCode"><pre class="sourceCode r"><code class="sourceCode r"><span><span class='co'># Collect the 50 estimated values of delta.X1 (the difference between the</span></span>
<span><span class='co'># exogenous regressor coefficients) into a vector</span></span>
<span><span class='va'>delta_X1_estimates</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/r/base/lapply.html'>sapply</a></span><span class='op'>(</span><span class='va'>estimates_list</span>, <span class='kw'>function</span><span class='op'>(</span><span class='va'>est</span><span class='op'>)</span> <span class='va'>est</span><span class='op'>@</span><span class='va'>param</span><span class='op'>[</span>,<span class='fl'>6</span><span class='op'>]</span><span class='op'>)</span></span>
<span></span>
<span><span class='co'># Compute performance measures </span></span>
<span><span class='va'>pm3</span> <span class='op'>&lt;-</span> <span class='fu'><a href='https://rdrr.io/pkg/PanelTM/man/perfm.html'>perfm</a></span><span class='op'>(</span>truepar <span class='op'>=</span> <span class='fl'>0.8</span> <span class='op'>+</span> <span class='fl'>0.5</span>, estpar <span class='op'>=</span> <span class='va'>delta_X1_estimates</span><span class='op'>)</span></span>
<span><span class='va'>pm3</span></span></code></pre></div>

```
An object of class "perfm"
Slot "trueval":
[1] 1.3

Slot "rb":
[1] -0.3119362

Slot "nrb":
[1] -0.4055171

Slot "rrmse":
[1] 1.18448

Slot "rmse":
[1] 1.539824
```

</div>


While this example is intended to illustrate the use of `perfm` to assess parameter recovery in simulation studies, a more comprehensive assessment of the finite-sample properties of the estimator implemented in `ptm3`, including parameter recovery and change-point detection, is provided by @DiLascio2026. This work reports an extensive Monte Carlo simulation study performed using the `ptm3` function in \CRANpkg{PanelTM}. We refer readers to that study for a detailed evaluation of the estimator's statistical performance.

# Computational performance and implementation details
This section discusses computational features of \CRANpkg{PanelTM} that are relevant for applied work. We begin by analyzing the computational performance of the most general estimator, `ptm3`, and study how runtime varies with the panel dimensions and with the inclusion of the bootstrap-based linearity test. Focusing on `ptm3` is without loss of generality, since it nests the simpler specification `ptm2` as a special case. We then discuss some numerical aspects of the estimation procedure, highlighting the differences between the matrix inversion strategies adopted by \CRANpkg{PanelTM} and Stata's `xthenreg` command when dealing with ill-conditioned or nearly singular matrices.

## Computational time
To assess the computational performance of `ptm3`, we conducted a set of simulation experiments designed to evaluate how runtime varies with the panel dimensions. The experiment was conducted using 64-bit R 4.6.1 on a machine equipped with an Intel® Core™ Ultra 7 255U processor and 32 GB of RAM. The simulated datasets were generated using the `simptm` function. We considered five panel configurations, namely \((n,T) =(20,20),(50,20),(100,20),(20,50),(50,50)\). For each configuration, 10 independent datasets were generated with a change point located at \(\textrm{CP}= T/2 \). A single third-way level (\(J=1\)) was considered since the computational cost of `ptm3` scales linearly in \(J\). This reflects the structure of the algorithm, which estimates each third-way regime separately. As a consequence, the computational cost for different values of \(J\) can be directly inferred from the baseline case. The data-generating process considered for the simulation study was

\[
y_{it}
=
(0.5 + 0.8x_{it})\boldsymbol{1}\{y_{i,t-1} \leq 3\}
+
(5 - 0.7x_{it})\boldsymbol{1}\{y_{i,t-1} > 3\}
+
\varepsilon_{it},
\]

where \(x_{it}\) follows an AR(1) process with autoregressive parameter \(0.2\), and \(\varepsilon_{it}\) is a Gaussian white noise with scale parameter equal to 1. For each simulated dataset, `ptm3` was estimated with `test.lin = FALSE`. Table \@ref(tab:ptm3-time) reports the relative computational times, obtained by normalizing the average runtime in each configuration by the average runtime of the baseline case \((n,T)=(20,20)\). 

<div class="layout-chunk" data-layout="l-body">

Table: (\#tab:ptm3-time)Relative computational time for `ptm3` without linearity test, normalized to the baseline configuration (n,T)=(20,20).

|statistic | n=20, T=20 | n=50, T=20 | n=100, T=20 | n=20, T=50 | n=50, T=50 |
|:---------|:----------:|:----------:|:-----------:|:----------:|:----------:|
|mean      |   1.000    |   1.147    |    1.725    |   61.655   |   50.085   |
|s.e.      |   0.054    |   0.005    |    0.005    |   0.053    |   0.033    |

</div>

The results show that the computational cost of `ptm3` increases substantially with the time dimension $T$, while the effect of increasing the number of statistical units $n$ is more moderate. This pattern is consistent with the structure of the estimator, since a larger time dimension increases the number of moment conditions and the size of the matrices involved in the GMM estimation. 

The computational burden induced by the bootstrap-based linearity test was also evaluated. For this purpose, only the baseline panel configuration \( (n,T)=(20,20) \) was considered. For each of the 10 simulated datasets, `ptm3` was estimated with `test.lin = TRUE` using 100, 250, and 500 bootstrap replications. Results are shown in Table \@ref(tab:ptm3-time-test) and the reported times are again normalized by the average runtime of `ptm3` without the linearity test. The bootstrap-based linearity test adds a sizable computational burden, as expected, because the testing procedure requires repeated evaluations of the GMM criterion over the threshold grid.

<div class="layout-chunk" data-layout="l-body">

Table: (\#tab:ptm3-time-test)Relative computational time for `ptm3` with bootstrap-based linearity test, normalized to the baseline configuration without test.

|statistic | BR = 100 | BR = 250 | BR = 500 |
|:---------|:--------:|:--------:|:--------:|
|mean      |  85.891  |  95.513  | 186.793  |
|s.e.      |  5.048   |  1.629   |  9.687   |

</div>


## `ptm2` versus `xthenreg`: technicalities 
Results obtained using `ptm2` may exhibit slight differences from those computed with Stata's `xthenreg` command, mainly because the two implementations handle the inversion of ill-conditioned or nearly singular matrices differently when constructing the weighting matrix and the GMM estimator. In `xthenreg`, non-positive-definite matrices are handled through the \(g_2\) inverse, where rows are sequentially inverted until the diagonal elements become zero or negative. In contrast, `ptm2` and `ptm3` use a matrix inversion routine that avoids stopping the estimation when the weighting matrix is singular or ill-conditioned, while preserving standard matrix inversion whenever it is numerically feasible. The routine first attempts a standard inversion using `solve()`. If this fails, it sequentially resorts to generalized inverse methods, namely `MASS::ginv()` and `pracma::pinv()`, followed by Cholesky-based inversion when applicable. For numerically symmetric matrices, it finally computes an eigenvalue-based pseudo-inverse. If all inversion procedures fail to produce a valid inverse or generalized inverse, the estimation procedure terminates without returning estimates, and the user receives the error message "All inversion methods failed." This represents the main numerical failure mode of the current implementation. Consequently, differences between estimates obtained with \CRANpkg{PanelTM} and `xthenreg` should be interpreted as implementation-related numerical differences rather than as differences in the underlying econometric estimator. 


# Discussion and conclusions
This paper introduces \CRANpkg{PanelTM}, an R package designed to estimate dynamic panel threshold models with two- or three-way structures. Built upon the generalized method of moments estimation approach of @Seo16 and its adaptation to three-way panels by @DiLascio2026, \CRANpkg{PanelTM} offers a substantial contribution to the toolbox available for modern panel data analysis. In particular, it provides a flexible and accessible framework capable of handling lagged dependent variables as threshold variables and endogenous and exogenous covariates, while allowing for threshold heterogeneity across a third dimension. Beyond model estimation, \CRANpkg{PanelTM} also offers functionalities for detecting regime switches via the `cpoint` function, simulating panel threshold data through the `simptm` function, and evaluating estimator performance using the `perfm` function. The package thus provides a comprehensive environment not only for applied researchers aiming to detect structural breaks in panel settings, but also for methodologists interested in conducting simulation studies or exploring theoretical properties of threshold estimators. Its implementation in an open-source software environment further enhances accessibility and reproducibility, offering an important tool for researchers in econometrics, biostatistics, and other fields dealing with dynamic, regime-switching processes in panel data.
```{.r .distill-force-highlighting-css}
```


## CRAN packages used {.appendix}

[plm](https://cran.r-project.org/package=plm), [OrthoPanels](https://cran.r-project.org/package=OrthoPanels), [pdynmc](https://cran.r-project.org/package=pdynmc), [panelr](https://cran.r-project.org/package=panelr), [lme4](https://cran.r-project.org/package=lme4), [pdR](https://cran.r-project.org/package=pdR), [PanelTM](https://cran.r-project.org/package=PanelTM)

## CRAN Task Views implied by cited packages {.appendix}

[CausalInference](https://cran.r-project.org/view=CausalInference), [ClinicalTrials](https://cran.r-project.org/view=ClinicalTrials), [Econometrics](https://cran.r-project.org/view=Econometrics), [Environmetrics](https://cran.r-project.org/view=Environmetrics), [MixedModels](https://cran.r-project.org/view=MixedModels), [Psychometrics](https://cran.r-project.org/view=Psychometrics), [SpatioTemporal](https://cran.r-project.org/view=SpatioTemporal)




