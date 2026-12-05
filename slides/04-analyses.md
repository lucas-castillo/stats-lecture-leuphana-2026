<!-- .slide: class="section" -->
# Analyses

--

<!-- .slide: class="figure" -->

## Is this sequence random?

![](../images/rng.png)

*All random sequences are possible*

--
<!-- .slide: class="img-right" -->
## Measures
![](../code/rg-norg/analysis/talk_plots/measures/1.png)
<!-- TODO: Make images bigger -->
--
<!-- .slide: class="img-right" -->
## Measures
![](../code/rg-norg/analysis/talk_plots/measures/2.png)

We consider the following measures:
- Repetitions
--
<!-- .slide: class="img-right" -->
## Measures
![](../code/rg-norg/analysis/talk_plots/measures/3.png)

We consider the following measures:
- Repetitions
- Adjacencies
--
<!-- .slide: class="img-right" -->
## Measures
![](../code/rg-norg/analysis/talk_plots/measures/4.png)

We consider the following measures:
- Repetitions
- Adjacencies
- Turning Points
--

<!-- .slide: class="img-right" -->

## Measures
![](../code/rg-norg/analysis/talk_plots/measures/5.png)

We consider the following measures:
- Repetitions
- Adjacencies
- Turning Points
- Distances

--
## Analysis Plan
- Are the measures different from randomness? <span style="color:var(--c-2)">*(yes)*</span>
- Are the measures different in both conditions? <span style="color:var(--c-2)">*(no)*</span>

<span class="fragment" style="color:var(--c-2)">(*Pre-registered hypotheses*)</span>
--

<!-- .slide: class="figure" -->

## Descriptive Analyses

![](../code/rg-norg/analysis/talk_plots/descriptives/1.png)

*Distribution of measures*

--

<!-- .slide: class="figure" -->

## Descriptive Analyses

![](../code/rg-norg/analysis/talk_plots/descriptives/2.png)

*Distribution of measures*

--

## Descriptive Analyses

|name           | mean|   sd|
|:--------------|----:|----:|
|Repetitions    | 0.03| 0.05|
|Adjacencies    | 0.26| 0.16|
|Turning Points | 0.44| 0.10|
|Distances      | 8.31| 6.09|

--
<!-- .slide: class="figure" -->
## Descriptive Analyses

![](../code/rg-norg/analysis/talk_plots/descriptives/3.png)

*Distribution of measures, compared to expectations from randomness (dashed)*

--
## Are people's measures different to randomness?

**One Sample t-test**  <!-- .element: class="fragment fade-in-then-semi-out" -->

<div class="fragment" style="font-size:.8em">

|name           | mean|   sd| expected| df|      t|p        |
|:--------------|----:|----:|--------:|--:|------:|:--------|
|Repetitions    | 0.03| 0.05|     0.04| 65|  -1.14|0.26     |
|Adjacencies    | 0.26| 0.16|     0.08| 65|   7.44|p < .001 |
|Turning Points | 0.44| 0.10|     0.63| 65| -12.54|p < .001 |
|Distances      | 8.31| 6.09|    13.90| 65|  -6.06|p < .001 |

</div>

--
## Any issues here?


Independence of errors? <!-- .element: class="fragment fade-in-then-semi-out" -->

In this analysis I get one measure per participant (avg. score across 2 sequences) before the analysis. <!-- .element: class="fragment fade-in-then-semi-out" -->

--
## Any issues here?


Independence of errors? 

In this analysis I get one measure per participant (avg. score across 2 sequences) before the analysis. 

$$ M_i = \frac12 (M_{RG, i} + M_{CTM, i})$$

--

## Any other issue?
Assumption of normality <!-- .element: class="fragment fade-in-then-semi-out" -->

![](../code/rg-norg/analysis/talk_plots/descriptives/3.png) <!-- .element: class="fragment fade-in-then-semi-out" -->

--
<!-- .slide: class="cols" -->

## Dealing with Normality
**Transform the data**
![](../code/rg-norg/analysis/talk_plots/descriptives/trans.png)
t-test with sqrt(R) -> $p = .002$
<!-- col -->
**Non-parametric test**
```r
wilcox.test(R, mu = expected_R)
```
$p = 0.04658$
--

<!-- .slide: class="figure" -->
## Are the two conditions different?

![](../code/rg-norg/analysis/talk_plots/comparisons/1.png)

--

<!-- .slide: class="figure" -->

## Are the two conditions different?

![](../code/rg-norg/analysis/talk_plots/comparisons/0.png)

*Group Level Differences between conditions (dashed line = expectations from randomness)*

--

<!-- .slide: class="figure" -->

## Are the two conditions different?

![](../code/rg-norg/analysis/talk_plots/comparisons/4.png)

*Per-participant differences between conditions (dashed line = expectations from randomness)*

--

## Are the two conditions different?

**Paired-samples t.test** <!-- .element: class="fragment fade-in-then-semi-out" -->

<div class="fragment">


|measure        | CTM_M| CTM_SD| RG_M| RG_SD| df|     t|    p|
|:--------------|-----:|-----:|----:|----:|--:|-----:|----:|
|Repetitions    |  0.04|  0.06| 0.03| 0.04| 29| -0.56| 0.58|
|Adjacencies    |  0.27|  0.17| 0.26| 0.15| 29| -1.57| 0.13|
|Turning Points |  0.43|  0.11| 0.44| 0.09| 29|  1.05| 0.30|
|Distances      |  8.33|  6.04| 8.30| 6.21| 29|  1.49| 0.15|

</div>

**We cannot reject the null hypothesis** <!-- .element: class="fragment fade-in-then-semi-out" -->