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

Version 1.9.2 can be downloaded from
`<https://github.com/grzegorzmazur/yacas/archive/v1.9.2.zip>`_ or
`<https://github.com/grzegorzmazur/yacas/archive/v1.9.2.tar.gz>`_,
while the current development version is accessible from
`<https://github.com/grzegorzmazur/yacas/archive/develop.zip>`_.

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
   xeus-zmq 4 and xtl. Disabled by default. Once yacas is installed, execute
   ``xeus-yacas install --user`` to make the kernel available in Jupyter.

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

The console program is for Node.js 25 or newer: ``node build_wasm/cyacas/yacas/yacas.js -pc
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
newer: yacas uses JavaScript Promise Integration to continue on another stack
when the one of the browser gets full.
