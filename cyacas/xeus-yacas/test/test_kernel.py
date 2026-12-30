#!/usr/bin/env python3
"""Test an installed xeus-yacas kernel over the Jupyter protocol.

usage: test_kernel.py path/to/bin/xeus-yacas [unittest options]

Needs jupyter_client. Images made by gnuplot are tested only if it is available.
"""

import base64
import json
import os
import queue
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
import xml.etree.ElementTree

from jupyter_client.kernelspec import KernelSpecManager
from jupyter_client.manager import KernelManager

# seconds, much more than needed even on a busy machine
TIMEOUT = 60

PLOTLY = "application/vnd.plotly.v1+json"
SVG = "image/svg+xml"

KERNEL = None


class InstallTest(unittest.TestCase):
    """Jupyter finds the kernel where the program installs it."""

    def install(self, *options, **variables):
        """Install with these variables set, return the path of the program."""
        env = {
            name: value
            for name, value in os.environ.items()
            if name not in ("JUPYTER_DATA_DIR", "XDG_DATA_HOME")
        }
        env.update(variables)
        subprocess.run(
            [KERNEL, "install", *options], check=True, timeout=TIMEOUT, env=env
        )
        specs = subprocess.run(
            [sys.executable, "-m", "jupyter_client.kernelspecapp", "list", "--json"],
            check=True,
            timeout=TIMEOUT,
            env=env,
            stdout=subprocess.PIPE,
        )
        return json.loads(specs.stdout)["kernelspecs"]["yacas"]["spec"]["argv"][0]

    def assert_kernel(self, path):
        self.assertTrue(os.path.samefile(path, shutil.which(KERNEL)), path)

    def test_user(self):
        with tempfile.TemporaryDirectory() as directory:
            home = {"HOME": directory, "APPDATA": directory}
            self.assert_kernel(self.install("--user", **home))

    def test_data_dir(self):
        with tempfile.TemporaryDirectory() as directory:
            self.assert_kernel(self.install("--user", JUPYTER_DATA_DIR=directory))

    def test_path_not_ascii(self):
        """The path of the program gets into kernel.json in UTF-8."""
        with tempfile.TemporaryDirectory() as directory:
            target = os.path.join(directory, "\u00f3")
            os.mkdir(target)
            kernel = shutil.copy(shutil.which(KERNEL), target)
            subprocess.run(
                [kernel, "install", "--prefix", directory], check=True, timeout=TIMEOUT
            )
            spec = os.path.join(directory, "jupyter", "kernels", "yacas", "kernel.json")
            with open(spec, encoding="utf-8") as f:
                path = json.load(f)["argv"][0]
            self.assertTrue(os.path.samefile(path, kernel), path)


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

    def test_soft_errors(self):
        """Errors which don't stop a calculation are printed, but only once."""
        output = self.execute("Solve((x-1)*(x^5-x-1), x)")
        self.assertEqual(output["text/plain"], "{x==1}")
        self.assertIn("cannot find all solutions", output["stdout"])
        output = self.execute("IsError(\"Solve'Fails\")")
        self.assertEqual(output["text/plain"], "True")
        self.assertNotIn("stdout", output)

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

    def plot(self, code):
        """Draw a plot, check that it can be shown, return the Plotly figure."""
        output = self.execute(code)
        self.assertEqual(set(output), {PLOTLY, SVG, "text/html", "text/plain"})
        self.assertIn("svg", xml.etree.ElementTree.fromstring(output[SVG]).tag)
        # NaN and Infinity aren't valid in JSON
        figure = json.dumps(output[PLOTLY], allow_nan=False)
        self.assertNotIn("$", output["text/plain"])
        # the same figure and image are also in the page
        page = output["text/html"]
        self.assertEqual(page.count("</script>"), 1)
        script = page.split("const figure = ")[1].split(";\n")[0]
        self.assertEqual(json.loads(script), json.loads(figure))
        self.assertIn(base64.b64encode(output[SVG].encode()).decode(), page)
        return output[PLOTLY]

    def test_plot_2d(self):
        figure = self.plot("Plot2D({x^2,2*x},0:3)")
        square, line = figure["data"]
        self.assertEqual((square["name"], line["name"]), ("x^2", "2*x"))
        self.assertEqual((square["x"][0], square["x"][-1]), (0, 3))
        for x, y in zip(square["x"], square["y"]):
            self.assertAlmostEqual(y, x * x, places=6)
        self.assertEqual(figure["layout"]["xaxis"]["range"], [0, 3])

    def test_plot_2d_pole(self):
        for function in ("1/x", "1/x^2"):
            with self.subTest(function):
                (curve,) = self.plot(f"Plot2D({function},-1:1)")["data"]
                gaps = [x for x, y in zip(curve["x"], curve["y"]) if y is None]
                self.assertEqual(len(gaps), 1)
                self.assertAlmostEqual(gaps[0], 0)

    def test_plot_2d_label(self):
        """Names of functions must not end the script or be taken for HTML."""
        figure = self.plot(
            "Xeus'Plot2D'Data({{{0,1},{1,Infinity},{2,Undefined},{3,2}}},"
            '{{"yname",{"a<b></script>"}},{"xname","x"},{"xrange",{0,3}}})'
        )
        self.assertEqual(figure["data"][0]["name"], "a&lt;b&gt;&lt;/script&gt;")
        self.assertEqual(figure["data"][0]["y"], [1, None, None, 2])

    def test_plot_3d(self):
        figure = self.plot("Plot3DS(x*y,0:1,0:2)")
        (surface,) = figure["data"]
        points = list(zip(surface["x"], surface["y"], surface["z"]))
        for x, y, z in points:
            self.assertAlmostEqual(z, x * y, places=6)
        # the triangles cover the whole rectangle
        area = 0
        for triangle in zip(surface["i"], surface["j"], surface["k"]):
            a, b, c = (points[n] for n in triangle)
            area += (b[0] - a[0]) * (c[1] - a[1]) - (c[0] - a[0]) * (b[1] - a[1])
        self.assertAlmostEqual(area / 2, 2, places=6)

    def test_plot_3d_range(self):
        """The colors are spread over the visible part of the surface."""
        figure = self.plot("Plot3DS(1/(x^2+y^2),-1:1,-1:1,zrange=0:20)")
        self.assertEqual(figure["layout"]["scene"]["zaxis"]["range"], [0, 20])
        (surface,) = figure["data"]
        self.assertEqual((surface["cmin"], surface["cmax"]), (0, 20))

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
