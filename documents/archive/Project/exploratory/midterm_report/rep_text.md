---
title: "Untitled"
author: "John Doe"
date: "November 10, 2016"
output:
  bookdown::html_document2:
    fig_caption: yes
    keep_md: yes
    toc: yes
documentclass: article
link-citations: yes
linkcolor: blue
---
<style>
body {
text-align: justify}
</style>

<script type="text/x-mathjax-config">
MathJax.Hub.Config({
  TeX: { equationNumbers: { autoNumber: "AMS" } }
});
</script>




Let $X_1, \ldots, X_n$ be a random sample from the distribution $\mathscr{G}$ which is
modelled by a parametric family $\mathscr{F}_\theta$, $\theta \in \Theta$. We wish to estimate the value of the model parameter $\theta$ by choosing the model density which gives the closest fit to the
data.**_One of our main aims in this project is to estimate the parameter $\theta$ efficiently and robustly, and study behaviour of said estimator._**

In the case with discrete models, our aim here is to estimate the unknown parameter $\theta$ by making use of relative frequencies of values observed in a given sample. Standard approaches involve finding the following minimum distance estimator $\hat{\theta}$ of  $\theta$, based on the disparity $\rho_C$ (assuming such a minimum exists): 

$$\begin{equation} (\#eq:binom)
f\left(k\right) = \binom{n}{k} p^k\left(1-p\right)^{n-k} 
\end{equation}$$



$$\hat{\theta} = \underset{\theta \ \in \ {\Theta}}{\mathrm{argmin}} \ \rho_C (d_n, f_\theta) \eqno{(6)}$$
where $d_n (x)$ is the relative frequency of the value $x$ in the random sample described above and $f_\theta$ be the associated class of model densities.

As is evident, this approach will give rise to some challenges in case of continuous models. The data are discrete, but, unlike the previous setup, the model is continuous. The previous approach of using relative frequencies to represent a non-parametric density estimate of the true model will no longer work here. As an alternative, we have to use some form of _non-parametric smoothing such as kernel density estimation_ to produce a continuous estimate of the true density. Some problems of this approach include (1) the associated complications of non parametric smoothing such as those related to bandwidth selection in continuous models; these problems are inherited by the minimum distance estimator constructed in this manner and (2) slow rate of convergence of the non-parametric density estimate to the density of the true model in higher dimensions -- as a result, the estimator under consideration requires additional fits to have appropriate rates of convergence.



Basu and Lindsay (1994) considered another modification of this approach, where the model is smoothed with the same kernel as the data to reduce the dependence of the procedure on the smoothing method. Although this procedure largely reduces the effect of the bandwidth, the process still involves a non-parametric smoothing component. 

We look at another approach: **density based minimum divergence methods under the class of Bregman divergences**. Consider a parametric family of distributions $\mathscr{F}_\theta$. Let $f_\theta$ be the associated class of model densities. Let us look at three separate estimators.

