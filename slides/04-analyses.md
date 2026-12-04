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
- Are the measures different from randomness? *(yes)*
- Are the measures different in both conditions? *(no)*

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

**One Sample t test** 

<div class="fragment" style="font-size:.8em">

|name           | mean|   sd| expected| df|      t|p        |
|:--------------|----:|----:|--------:|--:|------:|:--------|
|Repetitions    | 0.03| 0.05|     0.04| 65|  -1.23|0.22     |
|Adjacencies    | 0.26| 0.16|     0.08| 65|   9.36|p < .001 |
|Turning Points | 0.44| 0.10|     0.63| 65| -15.45|p < .001 |
|Distances      | 8.31| 6.09|    13.90| 65|  -7.50|p < .001 |

</div>

