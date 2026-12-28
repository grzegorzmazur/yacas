#!/usr/bin/env python3
"""Test an installed yacas-gui: start it, calculate, plot, and take a picture.

usage: test_gui.py <program> <picture.png>

Needs the package websocket-client. Without a screen, set QT_QPA_PLATFORM to
offscreen.
"""

import base64
import json
import os
import subprocess
import sys
import time
import urllib.request

import websocket

PORT = 9327
# seconds, much more than needed even on a busy machine
TIMEOUT = 120

# the last evaluated cell and its output, like in yacas-gui/test/gui_test.cpp
CELL = "$('#expression_0').prev('tbody')"
OUTPUT = CELL + ".find('.Out div').first()"


class Page:
    """The page of the program, controlled with the protocol of the DevTools."""

    def __init__(self, process):
        end = time.monotonic() + TIMEOUT
        while True:
            if process.poll() is not None:
                sys.exit(f"the program ended with status {process.returncode}")
            try:
                with urllib.request.urlopen(
                    f"http://127.0.0.1:{PORT}/json/list", timeout=TIMEOUT
                ) as f:
                    pages = [p for p in json.load(f) if "yacas_gui.html" in p["url"]]
                if pages:
                    break
            except OSError:
                pass
            if time.monotonic() > end:
                sys.exit("the program doesn't show its page")
            time.sleep(0.5)
        self.socket = websocket.create_connection(
            pages[0]["webSocketDebuggerUrl"], timeout=TIMEOUT, suppress_origin=True
        )
        self.id = 0

    def call(self, method, **params):
        self.id += 1
        self.socket.send(json.dumps({"id": self.id, "method": method, "params": params}))
        while True:
            message = json.loads(self.socket.recv())
            if message.get("id") == self.id:
                if "error" in message:
                    raise RuntimeError(message["error"])
                return message["result"]

    def js(self, code):
        result = self.call("Runtime.evaluate", expression=code, returnByValue=True)
        if "exceptionDetails" in result:
            raise RuntimeError(result["exceptionDetails"])
        return result["result"].get("value")

    def is_true(self, condition):
        try:
            return self.js(f"Boolean({condition})")
        except RuntimeError:
            # the page is still loading
            return False

    def wait_for(self, condition):
        end = time.monotonic() + TIMEOUT
        while not self.is_true(condition):
            if time.monotonic() > end:
                self.picture()
                sys.exit(f"timeout: {condition}")
            time.sleep(0.2)

    def calculate(self, expression):
        editor = "$('#inputExpression')[0].editor"
        self.js(f"{editor}.setValue({json.dumps(expression)}); {editor}.focus(); evaluateCurrent();")
        self.wait_for("$('img[src*=progressbar]').length === 0")
        return self.js(OUTPUT + "[0].yacasExpression")

    def picture(self):
        data = self.call("Page.captureScreenshot")["data"]
        with open(sys.argv[2], "wb") as f:
            f.write(base64.b64decode(data))


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)

    env = dict(os.environ)
    env["QTWEBENGINE_REMOTE_DEBUGGING"] = f"127.0.0.1:{PORT}"
    # build machines have no graphics driver, and often no rights for the sandbox;
    # only our own page is loaded
    env.setdefault("QTWEBENGINE_CHROMIUM_FLAGS", "--disable-gpu")
    env["QTWEBENGINE_DISABLE_SANDBOX"] = "1"

    process = subprocess.Popen([sys.argv[1]], env=env)
    try:
        page = Page(process)
        page.wait_for("$('#inputExpression')[0].editor && window.yacas")
        # calculations need the scripts, typesetting and plots the resources
        for expression, result in (
            ("2+2", "4"),
            ("D(x) Sin(x)^2", "2*Cos(x)*Sin(x)"),
            ("Integrate(x) x*Exp(x)", "Exp(x)*x-Exp(x)"),
        ):
            found = page.calculate(expression)
            if found != result:
                sys.exit(f"{expression} is {found}, not {result}")
            page.wait_for(OUTPUT + ".find('.MathJax_CHTML').length > 0")
        page.calculate("Plot2D({Sin(x),Cos(x)},-5:5)")
        page.wait_for(OUTPUT + ".find('svg').length > 0")
        page.picture()
        print("yacas-gui works")
    finally:
        process.kill()
        process.wait()


if __name__ == "__main__":
    main()
