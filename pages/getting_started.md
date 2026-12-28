---
title: Getting started
teaser: A first session, and where to read on.
permalink: /getting_started/
---
The quickest way to try yacas is [yacas online]({{ site.online }}), which needs no installation. To have it on your computer, see the [downloads](/getting_started/downloads/). In a terminal, start it with `yacas`.

## A first session

Yacas reads a line after `In>` and prints its value after `Out>`. The names of functions begin with a capital letter, and case matters.

```
In> 2/3+1/6
Out> 5/6
In> N(Pi,20)
Out> 3.1415926535897932384626433
```

Fractions stay exact. `N` gives a decimal number, here with at least 20 digits.

```
In> D(x) Sin(x)*x^2
Out> Sin(x)*2*x+Cos(x)*x^2
In> Factor(x^4-1)
Out> (x^2+1)*(x+1)*(x-1)
In> Solve(x^2-3*x+2==0,x)
Out> {x==1,x==2}
```

An equation has two equal signs. Curly brackets make a list.

```
In> a:=x^2-1
Out> x^2-1
In> f(n):=n^2+1
Out> True
In> f(a)
Out> (x^2-1)^2+1
In> %
Out> (x^2-1)^2+1
```

`:=` gives a name to a value or defines a function, and `%` is the last result.

## Finding your way

`?Factor` shows what the manual says about `Factor`. `Example()` shows an example each time you type it. `restart` forgets all definitions, and `quit` ends yacas.

## Where to read on

* [Tutorial]({{ site.manual }}/tutorial/index.html): the language, step by step
* [Reference manual]({{ site.manual }}/reference_manual/index.html): all functions, by subject
* [Programming in yacas]({{ site.manual }}/programming_in_yacas/index.html): rules, patterns and your own library code
* [Book of algorithms]({{ site.manual }}/book_of_algorithms/index.html): the mathematics behind the functions
* [Questions and answers](/getting_started/faq/)
