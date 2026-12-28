=====
yacas
=====
-----------------------------------
Yet Another Computer Algebra System
-----------------------------------

:Manual section: 1

Synopsis
========

yacas [*OPTION*]... [*FILE*]... [-- *ARGUMENT*...]

yacas [*OPTION*]... **-i** *COMMAND*

Description
===========

Yacas is an easy to use, general purpose Computer Algebra System, a program for
symbolic manipulation of mathematical expressions. It uses its own programming
language designed for symbolic as well as arbitrary-precision numerical
computations. The system has a library of scripts that implement many of the
symbolic algebra operations; new algorithms can be easily added to the library.
Yacas comes with extensive documentation covering the scripting language, the
functionality that is already implemented in the system, and the algorithms we
used.

Without a *FILE* and the option **-i** it reads commands from the console. Every
*FILE* is a script, which is executed. The *ARGUMENT*\ s are for the scripts, which
get them with **CommandLineArguments()**.

Options
=======

Options with one letter can be combined, for example **-pc**.

**-b**
  do not print banner

**-c**
  do not print prompt

**-p**
  plain (dumb-terminal) mode, without line editing and history

**-f**
  read all of the standard input and execute it as one command

**-i** *COMMAND*
  execute COMMAND and exit; the result is printed only with e.g. **Echo()**.
  Options for it, like **--rootdir**, have to come first

**--execute** *COMMAND*
  execute COMMAND before reading from the console

**--rootdir** *DIRECTORY*
  directory of the yacas library; more than one can be given, separated by colons

**--init** *FILE*
  load FILE at the start instead of yacasinit.ys

**--read-eval-print** *EXPRESSION*
  evaluate EXPRESSION to read and execute commands, instead of **REP()**

**--patchload**
  load each FILE with **PatchLoad()** instead of **Load()**

**--texmacs**
  write the results for TeXmacs

**-d**
  print default scripts path and exit

**-v**, **--version**
  print yacas version and exit

**-h**, **--help**
  print a summary of the options and exit

Files
=====

*~/.yacasrc*
  loaded at the start

Other Documentation
===================

Full documentation at: `<https://yacas.readthedocs.io/>`_

