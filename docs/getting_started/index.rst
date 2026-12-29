***************
Getting started
***************

============
Installation
============

Yacas is available for a variety of platforms. See
`<http://www.yacas.org/getting_started/downloads/>`_ for binary packages
and installation instructions.

=========================
Installation from sources
=========================

Getting sources
---------------

The sources of the released versions are at
`<https://github.com/grzegorzmazur/yacas/releases>`_, while the current
development version is accessible from
`<https://github.com/grzegorzmazur/yacas/archive/master.zip>`_.

Versions are numbered by date: 26.12.0 is the first release of December 2026,
26.12.1 the second. The version before 26.12.0 was 1.9.1.

Compilation
-----------

Common build options
^^^^^^^^^^^^^^^^^^^^
`ENABLE_CYACAS_CONSOLE`
   Build text console for the native yacas engine. Enabled by default.

`ENABLE_CYACAS_GUI`
   Build graphical interface for the native yacas engine. Requires Qt 6.4 or
   newer with Qt WebEngine.
   Enabled by default.

`ENABLE_CYACAS_GUI_PRIVATE_CODEMIRROR`
   Use bundled copy of CodeMirror. Enabled by default.

`ENABLE_CYACAS_GUI_PRIVATE_MATHJAX`
   Use bundled copy of MathJax. Enabled by default.

`ENABLE_CYACAS_XEUS`
   Build native yacas kernel for Jupyter. Requires Boost, xeus 6,
   xeus-zmq 4 and xtl. Disabled by default. Jupyter finds the
   kernel by itself if yacas is installed in ``/usr``, ``/usr/local`` or the
   environment of Jupyter. Otherwise, and always in Windows, execute
   ``xeus-yacas install --user`` once yacas is installed.

`ENABLE_JYACAS`
   Build the Java yacas engine and text console for it. Disabled by default.

`ENABLE_DOCS`
   Generate HTML documentation. Disabled by default.

MacOS X
~~~~~~~

* Open ``Terminal`` window
* Change directory to the yacas source directory
* Execute

  .. code-block:: bash

     mkdir build
     cd build
     cmake -G Xcode [-Dcommon_option=value ...] ..

* Open generated project in ``Xcode`` and build the Release variant

Microsoft Windows
~~~~~~~~~~~~~~~~~

* Open ``Command Prompt`` window
* Change directory to the yacas source directory
* Execute

  .. code-block:: bat

     mkdir build
     cd build
     cmake -G "Visual Studio 14 2015 Win64" [-Dcommon_option=value ...] ..

* Open generated project in ``Visual Studio`` and build the Release variant

Linux
~~~~~

* Open ``Terminal`` window
* Change directory to the yacas source directory
* Execute

  .. code-block:: bash

     mkdir build
     cd build
     cmake -DCMAKE_BUILD_TYPE=Release [-Dcommon_option=value ...] ..
     make

* To install newly built binaries execute ``make install``

Java
~~~~
* Open ``Terminal`` or ``Command Prompt`` window
* Change directory to the yacas source directory
* Execute ``ant jar``


WebAssembly
~~~~~~~~~~~

yacas can be compiled to WebAssembly with `Emscripten
<https://emscripten.org>`_ 4.0.9 or newer:

.. code-block:: bash

   emcmake cmake -S . -B build_wasm -DCMAKE_BUILD_TYPE=Release -DENABLE_CYACAS_GUI=OFF
   cmake --build build_wasm
   ctest --test-dir build_wasm

The console program is for Node.js: ``node build_wasm/cyacas/yacas/yacas.js -pc
--rootdir scripts``.

yacas online
~~~~~~~~~~~~

`JupyterLite <https://jupyterlite.readthedocs.io>`_ with the yacas kernel is a
web site where everything, also the kernel, runs in the browser. It needs only a
server for static files. To build it, install Emscripten and Ninja, and execute

.. code-block:: bash

   python3 -m venv venv
   source venv/bin/activate
   pip install --require-hashes -r cyacas/xeus-yacas/lite/requirements.txt
   cyacas/xeus-yacas/lite/build.sh build_lite
   python3 -m http.server --directory build_lite/site/out

and open http://localhost:8000/yacas_online.html.

Another page can show a console in a frame, with code to run at the start:

.. code-block:: html

   <iframe src="https://example.org/yacas/repl/index.html?kernel=yacas&amp;code=Factor(x%5E6-1)"
       width="100%" height="300"></iframe>

A calculation can be stopped only by restarting the kernel, which forgets the
definitions. JupyterLite doesn't pass interrupts to the kernel.

It needs Chrome or Edge 137, Firefox 153, Safari 27, or iOS or iPadOS 27, or
newer, because the kernel uses JavaScript Promise Integration.

.. _command-line:

============
Command line
============

The yacas console is started as

.. code-block:: bash

   yacas [OPTION]... [FILE]... [-- ARGUMENT...]

Without a ``FILE`` and the option ``-i`` it reads commands from the console, or
from the standard input. Every ``FILE`` is a script; they are executed in turn,
and yacas exits. The arguments which follow ``--`` are for the scripts, which get
them with :func:`CommandLineArguments`:

.. code-block:: bash

   yacas script.ys -- 12 x^2

Options with one letter can be combined, for example ``yacas -pc``.

``-b``
   Don't print the banner.

``-c``
   Don't print the prompts ``In>`` and ``Out>``.

``-p``
   Plain console, without line editing and history. For using yacas from another
   program, or with input from a file.

``-f``
   Read all of the standard input and execute it as one command.

``-i COMMAND``
   Execute ``COMMAND`` and exit. The result isn't printed; use for example
   ``yacas -i "Echo(1+1)"``. Options for it, like ``--rootdir``, have to come
   first.

``--execute COMMAND``
   Execute ``COMMAND`` before reading from the console.

``--rootdir DIRECTORY``
   The directory of the yacas library, for example the directory ``scripts`` of
   the source code. More than one can be given, separated by colons, or by
   semicolons on Windows.

``--init FILE``
   Load ``FILE`` at the start instead of ``yacasinit.ys``.

``--read-eval-print EXPRESSION``
   Evaluate ``EXPRESSION`` to read and execute commands, instead of ``REP()``. If
   it is empty, the program does it itself.

``--patchload``
   Load every ``FILE`` with :func:`PatchLoad` instead of :func:`Load`.

``--texmacs``
   Write the results for TeXmacs.

``-d``
   Print the directory of the yacas library and exit.

``-v``, ``--version``
   Print the version and exit.

``-h``, ``--help``
   Print a summary of the options and exit.

At the start yacas loads the file ``.yacasrc`` from the home directory, if there is
one, or ``yacas\yacasrc`` from the application data directory on Windows.

In the console, ``quit`` or ``Exit()`` ends yacas, ``restart`` starts it again
without the definitions made before, and ``?name`` shows the description of a
function in the manual.
