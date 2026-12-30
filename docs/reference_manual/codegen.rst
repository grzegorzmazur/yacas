===============
Code generation
===============

This chapter describes the functions which write C and C++ code to compute
expressions and their derivatives.

:func:`WriteCFunction` and :func:`WriteCppFunction` write a complete function.
Where the code has to fit in with other code, for example in a template
processed by :func:`PatchLoad`, it can be written in parts, with the expression
graph and the code writer on which they are built.

Every subexpression which is needed more than once is computed once and kept in
a variable, also if it is needed in several of the expressions or in
derivatives of different orders. The derivatives are found from the
subexpressions, and not from the whole expressions, so the derivatives of high
orders can be found too, although they would be very large if they were written
in full.

.. note::

   Floating-point numbers in the expressions are written with the digits they
   have. Set the precision with :func:`Builtin'Precision'Set` to 17 digits before
   the expressions are created, if they are to have the precision of a
   ``double``.

Writing functions
-----------------

.. function:: WriteCFunction(name, args, exprs, [option=value, ...])
              WriteCppFunction(name, args, exprs, [option=value, ...])

   write a C or C++ function which computes expressions and their derivatives

   :param name: string, the name of the function
   :param args: list of the arguments of the function
   :param exprs: an expression, or a list of expressions
   :param option: name of an option
   :param value: value of the option

   A single expression without derivatives is the value of the function.
   Otherwise the function has one more argument, an array for the results, with
   the values of the first expression, its derivatives by their order, then those
   of the second expression, and so on. Only one of the derivatives which differ
   in the order of the variables is computed. Comments before the function say
   what is in each element of the array.

   The arguments are variables or pairs ``{type, variable}``, where ``type`` is a
   string. The latter are not among the variables of the derivatives, unless
   they are given in the option ``variables``.

   The code is written to the current output. The functions return the list of
   the contents of the array, as pairs of the number of the expression and the
   list of the variables with respect to which it is differentiated.

   The options, which can also be given as a list of pairs like
   ``{{"order", 2}}`` (see :func:`Options`), are

   ``order``
      the highest order of the derivatives, 0 by default

   ``variables``
      the list of the variables of the derivatives, by default those in ``args``.
      They can be elements of an array, like ``p[0]``.

   ``type``
      the type of the arguments and of the results, ``"double"`` by default

   ``output``
      the name of the array for the results, ``"out"`` by default

   ``prefix``
      the variables in the function are named with this prefix and a number. It is
      ``"t"`` by default. Names which are already in use are left out.

   ``reserved``
      the list of other names known in the code around the function. The
      expressions can use them, and the variables in the function are not given
      these names.

   Constants, like :data:`Pi`, are defined in the function. Any other variable
   which is neither an argument nor reserved is an error, and so is a function
   whose derivative isn't known.

   :Example:

   ::

      In> WriteCFunction("spring", {x, k}, k*x^2/2);
      double spring(double x, double k)
      {
          return ( k * pow(x, 2))  / 2.;
      }
      Out> {{1,{}}};
      In> WriteCppFunction("lj", {r}, 4*(r^(-12) - r^(-6)), order=2);
      // out[0]: f
      // out[1]: df/dr
      // out[2]: d2f/drdr
      void lj(double r, double* out)
      {
          out[0] = 4. * ( std::pow(r, -12) - std::pow(r, -6)) ;
          out[1] = 4. * ( -12. * std::pow(r, -13) - -6. * std::pow(r, -7)) ;
          out[2] = 4. * ( -12. * -13. * std::pow(r, -14) - -6. * -7. * std::pow(r, -8)) ;
      }
      Out> {{1,{}},{1,{r}},{1,{r,r}}};

   Functions defined piecewise are written with :func:`Conditional`. ``Max``,
   ``Min`` and ``Sign`` are written in the same way::

      In> WriteCFunction("clamp", {x}, {Conditional(x > 0, x^2, 0), Max(x, 1)}, order=1);
      // out[0]: f1
      // out[1]: df1/dx
      // out[2]: f2
      // out[3]: df2/dx
      void clamp(double x, double* out)
      {
          out[0] = (0 < x ? pow(x, 2) : 0.);
          out[1] = (0 < x ? 2. * x : 0.);
          out[2] = (x < 1 ? 1. : x);
          out[3] = (x < 1 ? 0. : 1.);
      }
      Out> {{1,{}},{1,{x}},{2,{}},{2,{x}}};

   .. seealso:: :func:`CForm`, :func:`CppForm`, :func:`Conditional`, :func:`CSE`,
                :func:`Options`

Expression graphs
-----------------

An expression graph holds expressions and their derivatives. Each distinct
subexpression is one node of the graph. Nodes are represented by atoms, whose
names have no meaning. Numbers and variables stand for themselves.

.. function:: ExprGraph'Create()

   create an empty expression graph

.. function:: ExprGraph'Add(graph, expr)

   add an expression to a graph

   :param graph: an expression graph
   :param expr: an expression, or a list of expressions

   Returns the node of the expression, or the list of the nodes of the expressions
   in the list. An expression which is already in the graph is not added again.

.. function:: ExprGraph'D(graph, node, var)

   find the derivative of a node

   :param graph: an expression graph
   :param node: a node of the graph, or a list of nodes
   :param var: a variable, or another expression which is differentiated as one,
      like ``p[1]``

   The derivative is added to the graph, and its node is returned.

.. function:: ExprGraph'Derivatives(graph, node, vars, order)

   find all the derivatives of a node up to a given order

   :param graph: an expression graph
   :param node: a node of the graph
   :param vars: list of variables
   :param order: the highest order

   Returns a list whose element ``n+1`` is the list of the derivatives of order
   ``n``, as pairs ``{indices, node}``. The indices are the positions in ``vars``
   of the variables, in ascending order.

.. function:: ExprGraph'Expr(graph, node)

   the expression a node stands for

   :param graph: an expression graph
   :param node: a node of the graph, or a list of nodes

   :Example:

   ::

      In> g := ExprGraph'Create();
      In> n := ExprGraph'Add(g, Sin(x*y)^2);
      In> d := ExprGraph'D(g, n, x);
      In> ExprGraph'Expr(g, d);
      Out> 2*Sin(x*y)*Cos(x*y)*y;

Code writers
------------

.. function:: CodeWriter'Create(graph, nodes)
              CodeWriter'Create(graph, nodes, options)

   create a writer for the nodes of a graph

   :param graph: an expression graph
   :param nodes: list of all the nodes which will be written
   :param options: list of pairs ``{option, value}``

   The writer keeps what has been written, so the code can be written in parts
   which share their variables. The options are

   ``"form"``
      the function which writes expressions, ``"CForm"`` by default, ``"CppForm"``,
      or the name of another function which returns a string

   ``"prefix"``
      the prefix of the names of the variables, ``"t"`` by default

   ``"declaration"``
      what precedes the name of a variable where it is defined,
      ``"const double"`` by default

   ``"reserved"``
      list of names which can't be used for the variables, besides those in the
      expressions

   ``"zeros"``
      :data:`False` to leave out the assignments of 0

.. function:: CodeWriter'Write(writer, outputs, indent)

   write assignments, and the variables which they need

   :param writer: a code writer
   :param outputs: list of ``{target, node}`` or ``{target, node, guard}``
   :param indent: string, written before each line

   ``target`` and ``guard`` are strings with code. An assignment with a guard is
   made only if it is true. The variables are computed in any case.

.. function:: CodeWriter'WriteBlock(writer, output, indent)

   write an assignment and the variables it needs as a conditional block

   :param writer: a code writer
   :param output: ``{target, node, guard}``
   :param indent: string, written before each line

   The variables are local to the block, and computed only if the guard is true.

   :Example:

   Here ``g``, ``n`` and ``d`` are those of the example above::

      In> w := CodeWriter'Create(g, {n, d}, {{"form", "CppForm"}});
      In> CodeWriter'Write(w, {{"result.f", n}}, "    ");
          const double t1 = x * y;
          const double t2 = std::sin(t1);
          result.f = std::pow(t2, 2);
      Out> True;
      In> CodeWriter'Write(w, {{"result.dx", d, "order > 0"}}, "    ");
          if (order > 0)
              result.dx = 2. * t2 * std::cos(t1) * y;
      Out> True;

Common subexpressions
---------------------

.. function:: CSE(expr)
              CSE(expr, prefix)

   common subexpression elimination

   :param expr: an expression, or a list of expressions
   :param prefix: string, the prefix of the names

   Finds the subexpressions which occur more than once in ``expr``, and gives them
   names. Returns ``{expr', {{name, value}, ...}}``, where ``expr'`` is ``expr``
   with the subexpressions replaced by their names. The values can use the names
   which come before them. The elements of a list share the names.

   The names are the prefix and a number, or unique constants if there is no
   prefix. They are never those of variables in ``expr``.

   Rational numbers and lists get no names. Functions with a variable of their own,
   like ``Sum`` and ``Integrate``, and unevaluated derivatives and limits are taken
   as a whole.

   :Example:

   ::

      In> CSE(Sin(x+y)^2 + Cos(x+y))
      Out> {Sin(C36)^2+Cos(C36),{{C36,x+y}}};
      In> CSE({Exp(-x^2), x*Exp(-x^2)}, "t")
      Out> {{t1,x*t1},{{t1,Exp(-x^2)}}};

   .. seealso:: :func:`WriteCFunction`

Functions of your own
---------------------

A function which yacas leaves unevaluated is written as a call of a function with
the same name. To differentiate it, add a rule for its derivative, and to write it
in another way, a rule for :func:`CForm` or :func:`CppForm`. These are protected
library functions, whose files have to be loaded first::

   Use("deriv.rep/code.ys");
   UnProtect(Deriv);
   2 # (Deriv(_var) Log1p(_x)) <-- (Deriv(var) x)/(1 + x);
   Protect(Deriv);

   Use("c_form.rep/code.ys");
   UnProtect(CppForm);
   50 # CppForm(Log1p(_x), _p) <-- ConcatStrings("std::log1p(", CppForm(x), ")");
   Protect(CppForm);

The second argument of the latter is the precedence of the operator around the
expression.
