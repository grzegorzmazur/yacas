#!/usr/bin/env python3
"""Test yacas online, the kernel in JupyterLite, in a real browser.

usage: test_lite.py path/to/site chrome|firefox|safari [unittest options]

Needs selenium, the browser and its driver. The path of the browser can be
given in the environment variable BROWSER_BINARY.
"""

import functools
import http.server
import json
import os
import sys
import threading
import time
import unittest
import urllib.parse

from selenium import webdriver
from selenium.common.exceptions import WebDriverException
from selenium.webdriver.safari.service import Service as SafariService
from selenium.webdriver.support.ui import WebDriverWait

# seconds, much more than needed even on a busy machine
TIMEOUT = 90

SITE = None
BROWSER = None


def start_safari(attempts=5):
    """Start Safari, whose driver sometimes ends before it does anything."""
    while True:
        attempts -= 1
        try:
            # another port each time, and what the driver says goes to the log
            return webdriver.Safari(service=SafariService(log_output=sys.stderr))
        except WebDriverException as error:
            if attempts == 0:
                raise
            print(f"trying again: {error.msg}", file=sys.stderr, flush=True)
            time.sleep(1)


def start_browser():
    binary = os.environ.get("BROWSER_BINARY")
    if BROWSER == "safari":
        return start_safari()
    if BROWSER == "chrome":
        options = webdriver.ChromeOptions()
        options.add_argument("--headless=new")
        options.add_argument("--no-sandbox")
    elif BROWSER == "firefox":
        options = webdriver.FirefoxOptions()
        options.add_argument("-headless")
    else:
        sys.exit(__doc__)
    if binary:
        options.binary_location = binary
    return {"chrome": webdriver.Chrome, "firefox": webdriver.Firefox}[BROWSER](options=options)


class Handler(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *_):
        pass


class LiteTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        handler = functools.partial(Handler, directory=SITE)
        server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), handler)
        cls.addClassCleanup(server.server_close)
        cls.addClassCleanup(server.shutdown)
        threading.Thread(target=server.serve_forever, daemon=True).start()
        cls.url = f"http://127.0.0.1:{server.server_port}/"

    def setUp(self):
        # changed notebooks are kept in the browser
        self.browser = start_browser()
        self.addCleanup(self.browser.quit)
        self.browser.set_window_size(1100, 900)

    def js(self, code):
        return self.browser.execute_script(code)

    def wait(self, condition):
        """Wait until a JavaScript expression is true and return its value."""
        return WebDriverWait(self.browser, TIMEOUT, 0.1).until(
            lambda _: self.js(f"return {condition}"), condition
        )

    def open_repl(self, code):
        """Run code in a new console."""
        self.browser.get(
            f"{self.url}repl/index.html?kernel=yacas&code={urllib.parse.quote(code)}"
        )

    def open_notebook(self, cells=None, page="notebooks/index.html?path=yacas.ipynb"):
        """Run the first notebook, or other cells in its place."""
        self.browser.get(self.url + page)
        self.wait("window.jupyterapp && jupyterapp.shell.currentWidget"
                  " && jupyterapp.shell.currentWidget.context"
                  " && jupyterapp.shell.currentWidget.context.isReady")
        if cells is not None:
            self.js(
                "const shared = jupyterapp.shell.currentWidget.context.model.sharedModel;"
                "shared.deleteCellRange(0, shared.cells.length);"
                f"shared.insertCells(0, {json.dumps(cells)}.map("
                "source => ({cell_type: 'code', source, metadata: {}})));"
            )
        self.wait("jupyterapp.shell.currentWidget.sessionContext.session?.kernel"
                  "?.status === 'idle'")
        self.run_all()

    def run_all(self):
        self.js("jupyterapp.commands.execute('notebook:run-all-cells');")

    # [execution count, outputs] of the code cells
    CELLS = (
        "jupyterapp.shell.currentWidget.context.model.sharedModel.cells"
        ".filter(c => c.cell_type === 'code').map(c => [c.execution_count, c.getOutputs()])"
    )

    def cells(self):
        return self.js(f"return JSON.parse(JSON.stringify({self.CELLS}))")

    def wait_for_all(self):
        self.wait(f"{self.CELLS}.every(c => c[0] !== null)")
        self.wait("jupyterapp.shell.currentWidget.sessionContext.session.kernel.status === 'idle'")
        return self.cells()

    def text(self, cell):
        self.assertEqual(len(cell[1]), 1, cell)
        return "".join(cell[1][0]["data"]["text/plain"])

    def test_first_notebook(self):
        """The notebook which visitors see works, also at the old address."""
        self.open_notebook(page="yacas_online.html")
        cells = self.wait_for_all()
        for _, outputs in cells:
            self.assertEqual([o["output_type"] for o in outputs], ["execute_result"])
        # Rubi's antiderivative of x*Exp(-x) (#445)
        self.assertEqual(self.text(cells[1]), "-(Exp(-x)+Exp(-x)*x)")
        self.assertIn("text/latex", cells[1][1][0]["data"])
        for plot in cells[-2:]:
            self.assertIn("image/svg+xml", plot[1][0]["data"])
        self.wait("document.querySelector('.jp-RenderedLatex mjx-container')")

    def test_repl(self):
        """Another page can show it in a frame, with code in the address."""
        self.open_repl("Factor(x^2-1)")
        self.wait("document.querySelector('.jp-OutputArea-output mjx-container')")

    def test_output_and_errors(self):
        self.open_notebook(['Echo("a"); 1/0;', "Sin("])
        self.wait(f"{self.CELLS}[0][1].length > 0")
        _, outputs = self.cells()[0]
        self.assertEqual("".join(outputs[0]["text"]), "a\n")

        self.open_notebook(["Sin("])
        self.wait(f"{self.CELLS}[0][1].length > 0")
        self.assertEqual(self.cells()[0][1][0]["output_type"], "error")

    def test_deep_recursion(self):
        """Neither the engine nor the browser runs out of stack (#709)."""
        prepare = (
            "x := a; y := a; For(i := 0, i < 100000, i++) [x := {x}; y := {y};];"
            's := "("; t := ")"; For(i := 0, i < 17, i++) [s := s : s; t := t : t;];'
            "10 # deep(0) <-- 0; 20 # deep(_n) <-- 1 + deep(n-1); MaxEvalDepth(100000000); 1;"
        )
        deep = [
            "deep(1000000)",
            "Eval(x)",
            "ToString() Write(x)",
            "x = y",
            "Subst(a, b) x",
            "Pattern'Create(x, True)",
            'FromString(s : "a" : t : ";") Read()',
        ]
        self.open_notebook(
            [prepare] + [f'TrapError([{code}; "done";], "error")' for code in deep]
            + ["2+2", "deep(2000)"]
        )
        self.assertEqual([self.text(c) for c in self.wait_for_all()[-2:]], ["4", "2000"])

    def test_restart_during_calculation(self):
        """The only way to stop a calculation in JupyterLite."""
        self.open_notebook(["While(True) [];"])
        self.wait("jupyterapp.shell.currentWidget.sessionContext.session.kernel.status === 'busy'")
        self.js(
            "window.restarted = false; jupyterapp.shell.currentWidget.sessionContext"
            ".session.kernel.restart().then(() => { window.restarted = true; });"
        )
        self.wait("window.restarted")
        self.js(
            "jupyterapp.shell.currentWidget.context.model.sharedModel.cells[0].setSource('1+1');"
        )
        self.run_all()
        self.assertEqual(self.text(self.wait_for_all()[0]), "2")


if __name__ == "__main__":
    if len(sys.argv) < 3:
        sys.exit(__doc__)
    SITE = os.path.abspath(sys.argv.pop(1))
    BROWSER = sys.argv.pop(1)
    unittest.main(verbosity=2)
