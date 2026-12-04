<!-- .slide: class="section" -->

# Conceptualization

(Press ↓ for slides in section; → for next section)

--

<!-- .slide: class="img-right" -->

## Random Generation Task

![](images/placeholder.svg)

- Participants produce a sequence of items at random [@baddeley1966CapacityGeneratingInformation]. <!-- .element: class="fragment fade-in-then-semi-out" -->
  > Attempt to generate a random sequence of numbers between 1 and 10. Imagine having these numbers written on pieces of paper placed in a hat. Shake the hat, draw out a piece of paper and read the number. Then put the paper back into the hat, shake it again, and draw another number out <!-- .element: style="font-size:.5em" --> https://www.lancaster.ac.uk/staff/towse/rgpage.html
- Typically paced [@towse1998RandomGenerationCentral] <!-- .element: class="fragment fade-in-then-semi-out" -->


--

## Random Generation Task

-  <!-- .element: class="fragment fade-in-then-semi-out" --> Write 11 digits (from 0 to 9), as per the instructions before.
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Compute the difference between consecutive items; e.g. 1,4,8,2 is *3, 4, -6*
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Count how many zeroes you have in your differences
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Raise your hand if you have one zero or more.
- <!-- .element: class="fragment fade-in-then-semi-out" style="color:var(--c-accent)" --> I expect fewer repetitions than a random sequence would have 
--

## Repetition Avoidance
- People don't repeat often enough. 
- The probability of having at least one repetition is 65%
  > ```r
    p.rep <- 1 - pbinom(q = 0, size = 10, prob = .1)
    ```

--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/binomial/1.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/binomial/1b.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/binomial/2.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/binomial/3.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/siggrid/1.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/siggrid/2.png)
--
## Repetition Avoidance
![](../code/rg-norg/analysis/talk_plots/siggrid/3.png)

--

## Why care?
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Deviations from randomness tell us something about mental processes 
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Mental processes are the same you are going to use elsewhere [@miyake2000UnityDiversityExecutive]
-  <!-- .element: class="fragment fade-in-then-semi-out" --> Different behaviour in severe mental illness [@salame2007InhibitionInappropriateResponses;@geisseler2016RandomNumberGeneration]
-  <!-- .element: class="fragment fade-in-then-semi-out" --> **Controlled task** where to test different theories

--
## Cut to the chase, Lucas...

Yes, sorry! Here we will care about the following: <!-- .element: class="fragment fade-in-then-semi-out" --> 

--

## Cut to the chase, Lucas...
Yes, sorry! Here we will care about the following:

> **Do people doing a random generation task behave differently than if they are saying things as they come to mind?**

