---
title: Questions and answers
permalink: /getting_started/faq/
---
## What is a computer algebra system?

A program which works with mathematical expressions, and not only with numbers. It does the long and tedious parts of a calculation for you, and its result can be a formula.

## Why can’t yacas solve my problem?

Yacas is developed by a small group of volunteers, and it can’t do everything that the big systems can. If the manual says that yacas should be able to solve it, ask in the [forum](https://groups.google.com/g/yacas).

Yacas consists of a small engine and a library written in its own language, which is easy to learn. So you can also add what is missing, and [contribute it]({{ site.source_code }}).

## Yacas gives an error or a wrong result. What now?

Most likely it is a bug, above all if the manual promises something else. Please [report it]({{ site.source_code }}/issues), with the input and the version. If you aren’t sure, ask in the [forum](https://groups.google.com/g/yacas) first.

## How can I use yacas from my own program?

* Start the console and talk to it through standard input and output. With `yacas -pc` it prints no prompts and uses no line editing.
* Link the C++ library, libyacas.
* In R, use the package [Ryacas](https://cran.r-project.org/package=Ryacas).

## Where does yacas run?

On Linux, macOS and Windows, on anything with Java, and in the [browser]({{ site.online }}). The [downloads](/getting_started/downloads/) list the packages.

## May I use it at work, or in a program which I sell?

Yacas is under the [GNU Lesser General Public License]({{ site.source_code }}/blob/master/COPYING), version 2.1 or later. You may use it for any purpose. The license says what applies when you pass yacas on, alone or as a part of something else.

## Is there a mailing list?

Yes, the [forum](https://groups.google.com/g/yacas) is also a mailing list.
