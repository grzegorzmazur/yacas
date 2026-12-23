#!/usr/bin/env python3
"""Test an installed xeus-yacas kernel over the Jupyter protocol.

usage: test_kernel.py path/to/bin/xeus-yacas [unittest options]

Needs jupyter_client. Plots are tested only if gnuplot is available.
"""

import base64
import os
import queue
import shutil
import subprocess
import sys
import tempfile
import time
import unittest

from jupyter_client.kernelspec import KernelSpecManager
from jupyter_client.manager import KernelManager

# seconds, much more than needed even on a busy machine
TIMEOUT = 60

KERNEL = None


class KernelTest(unittest.TestCase):
    """Every test gets a kernel of its own, so that they are independent."""

    @classmethod
    def setUpClass(cls):
        cls.directory = tempfile.mkdtemp()
        cls.addClassCleanup(shutil.rmtree, cls.directory, ignore_errors=True)
        subprocess.run(
            [KERNEL, "install", "--prefix", cls.directory],
            check=True,
            timeout=TIMEOUT,
        )

    def setUp(self):
        specs = KernelSpecManager(
            kernel_dirs=[os.path.join(self.directory, "jupyter", "kernels")]
        )
        self.manager = KernelManager(kernel_name="yacas", kernel_spec_manager=specs)
        self.manager.start_kernel()
        self.addCleanup(self.manager.cleanup_resources)
        self.addCleanup(self.manager.shutdown_kernel, now=True)
        self.client = self.manager.client()
        self.client.start_channels()
        self.addCleanup(self.client.stop_channels)
        self.client.wait_for_ready(timeout=TIMEOUT)

    def finish(self, request):
        """Wait until the request is done, return its reply and its output."""
        output = {}
        while True:
            try:
                message = self.client.get_iopub_msg(timeout=TIMEOUT)
            except queue.Empty:
                self.fail("the kernel doesn't answer")
            if message["parent_header"].get("msg_id") != request:
                continue
            content = message["content"]
            if message["msg_type"] == "status":
                if content["execution_state"] == "idle":
                    break
            elif message["msg_type"] == "stream":
                name = content["name"]
                output[name] = output.get(name, "") + content["text"]
            elif message["msg_type"] == "execute_result":
                output.update(content["data"])
        while True:
            reply = self.client.get_shell_msg(timeout=TIMEOUT)
            if reply["parent_header"].get("msg_id") == request:
                return reply["content"], output

    def execute(self, code):
        reply, output = self.finish(self.client.execute(code))
        self.assertEqual(reply["status"], "ok", reply)
        return output

    def start_endless_loop(self):
        request = self.client.execute("While(True) [];")
        while True:
            message = self.client.get_iopub_msg(timeout=TIMEOUT)
            if message["msg_type"] == "execute_input":
                break
        # announced just before the calculation starts
        time.sleep(1)
        return request

    def test_results(self):
        output = self.execute("1+1")
        self.assertEqual(output["text/plain"], "2")
        self.assertEqual(output["text/latex"], "$2$")
        # needs the scripts
        self.assertEqual(self.execute("D(x) Sin(x)")["text/plain"], "Cos(x)")
        self.assertEqual(self.execute("a := 3; a^2;")["text/plain"], "9")
        self.assertEqual(self.execute("% + 1")["text/plain"], "10")

    def test_string_with_quotes(self):
        self.execute(r'"a \"quoted\" word"')

    def test_output(self):
        self.assertEqual(self.execute('Echo("hello")')["stdout"].strip(), "hello")

    def test_error(self):
        reply, _ = self.finish(self.client.execute("Sin(1"))
        self.assertEqual(reply["status"], "error")
        self.assertTrue(reply["traceback"])
        self.assertEqual(self.execute("1+1")["text/plain"], "2")

    def test_completion(self):
        self.client.complete("1 + ArcS", 8)
        content = self.client.get_shell_msg(timeout=TIMEOUT)["content"]
        self.assertIn("ArcSin", content["matches"])
        self.assertEqual((content["cursor_start"], content["cursor_end"]), (4, 8))

    def test_interrupt(self):
        request = self.start_endless_loop()
        self.manager.interrupt_kernel()
        reply, _ = self.finish(request)
        self.assertEqual(reply["status"], "error")
        self.assertEqual(self.execute("1+1")["text/plain"], "2")

    def test_shutdown_while_running(self):
        self.start_endless_loop()
        process = self.manager.provisioner.process
        self.client.shutdown()
        self.assertEqual(process.wait(timeout=TIMEOUT), 0)

    def test_plot_data(self):
        for plot in ("Plot2D(x,0:1,output=data)", "Plot3DS(x*y,0:1,0:1,output=data)"):
            with self.subTest(plot):
                self.assertTrue(self.execute(plot)["text/plain"].startswith("{{{"))

    @unittest.skipUnless(shutil.which("gnuplot"), "gnuplot not found")
    def test_plot_images(self):
        for plot in ("Plot2D(x,0:1,output={})", "Plot3DS(x*y,0:1,0:1,output={})"):
            with self.subTest(plot.format("png")):
                output = self.execute(plot.format("png"))
                self.assertIn("image/png", output, output)
                png = base64.b64decode(output["image/png"])
                self.assertTrue(png.startswith(b"\x89PNG\r\n"))
            with self.subTest(plot.format("svg")):
                output = self.execute(plot.format("svg"))
                self.assertIn("image/svg+xml", output, output)
                self.assertIn("<svg", output["image/svg+xml"])


if __name__ == "__main__":
    if len(sys.argv) < 2 or sys.argv[1].startswith("-"):
        sys.exit(__doc__)
    KERNEL = os.path.abspath(sys.argv.pop(1))
    unittest.main(verbosity=2)
