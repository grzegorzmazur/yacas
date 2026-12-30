#!/usr/bin/env python3
"""Copy the JavaScript libraries of the GUI from npm into third_party/js.

To update a library, change its version here, run the script without the hash
to see the new one, and look at the changes with git.

    python3 utils/gui/vendor_js.py
"""

import base64
import hashlib
import io
import pathlib
import shutil
import sys
import tarfile
import urllib.request

ROOT = pathlib.Path(__file__).resolve().parents[2]

# package, version, sha512 as in the npm registry, directory, files; a name
# that ends with / is a directory, and "a -> b" renames a file
LIBRARIES = [
    ("codemirror", "5.65.21",
     "6teYk0bA0nR3QP0ihGMoxuKzpl5W80FpnHpBJpgy66NK3cZv5b/d/HY8PnRvfSsCG1MTfr92u2WUl+wT0E40mQ==", "codemirror", [
        "LICENSE",
        "addon/edit/closebrackets.js",
        "addon/edit/matchbrackets.js",
        "addon/hint/show-hint.css",
        "addon/hint/show-hint.js",
        "lib/codemirror.css",
        "lib/codemirror.js",
        "mode/yacas/yacas.js",
    ]),
    ("jquery", "4.1.0",
     "tnN2N83S+xD3yhmdBP4nnJ1XOO0Fl586rG23FA5h/JAe8XN3W9a1zGwDMltBptn+UpcqEKicnO61+jQ0EiF2fw==", "jquery", [
        "LICENSE.txt",
        "dist/jquery.min.js -> jquery.min.js",
    ]),
    ("jquery-ui", "1.14.2",
     "1gSl7PUjyipa2adSr780Ujk16faicrV7PjPPzPtvWk7tTqBnsqp67NNV9jZK2+BIxUPXWSnIUU/LBCgwgGZE+Q==", "jquery-ui", [
        "LICENSE.txt",
        "dist/jquery-ui.min.js -> jquery-ui.min.js",
        "dist/themes/base/jquery-ui.min.css -> jquery-ui.min.css",
        "dist/themes/base/images/ -> images/",
    ]),
    ("mathjax", "4.1.3",
     "BN/8Pkgn7G1pIDYJqd9md+JHsE/jydSYbyOZnSdSA0WziuVO8mRxdYiWFumkVVly/8U+hm9DpIIoWuvySverzw==", "mathjax", [
        "LICENSE",
        "core.js",
        "input/tex.js",
        "output/chtml.js",
        "startup.js",
    ]),
    ("@mathjax/mathjax-newcm-font", "4.1.3",
     "gzAB3dFHilHX1l5x2xUqRL+1jDQt3Fyza1DkEMVXWC4E8SvsGdlgEza47HYi2WhVcgfkvf4zgUGzuhbq3Pjlew==",
     "mathjax/fonts/mathjax-newcm-font", ["chtml.js", "chtml/"]),
    ("@mathjax/mathjax-stix2-font", "4.1.3",
     "DjJh93JuKodoYmvWawiqa22y/dwP+hn6/DN/DepFRFaRbdndNcSD3iBsBunSrLPFIJBS83mn4iR015YRPWZWhg==",
     "mathjax/fonts/mathjax-stix2-font", ["chtml.js", "chtml/"]),
    ("@mathjax/mathjax-tex-font", "4.1.3",
     "9B78brBEmmAwyumaREIyM1gF2HgDamDIXA36UyeXWxX7XrpLdmoSB5NLIf/c6tEA4L6xNrIdMxfgY6YX/kcSNw==",
     "mathjax/fonts/mathjax-tex-font", ["chtml.js", "chtml/"]),
    ("plotly.js-gl3d-dist-min", "4.4.0",
     "/GHMDSbjVD86s1m25MnNH7X5qBoDSqqq3ljo8RkmDipjpwSbXZgbjwtNRUFBdEu6nVT9OQT9L1ONzhznWdkVcg==", "plotly", [
        "LICENSE",
        "plotly-gl3d.min.js",
    ]),
    ("vis-network", "10.3.7",
     "Mr/P+3pJ27NDG4l6NrIEHsq0eyVW7BeLUCzNj0w0HioXDRu04PtE62nRfXa3y8rynKVI92mXXVYnpTnWMxKEtQ==", "vis-network", [
        "LICENSE-APACHE-2.0",
        "LICENSE-MIT",
        "standalone/umd/vis-network.min.js -> vis-network.min.js",
        "styles/vis-network.min.css -> vis-network.min.css",
    ]),
]


def download(package, version, sha512):
    name = package.split("/")[-1]
    url = f"https://registry.npmjs.org/{package}/-/{name}-{version}.tgz"

    with urllib.request.urlopen(url) as response:
        data = response.read()

    actual = base64.b64encode(hashlib.sha512(data).digest()).decode()
    if actual != sha512:
        sys.exit(f"{package} {version}: sha512 is\n{actual}\nand not\n{sha512}")

    archive = tarfile.open(fileobj=io.BytesIO(data), mode="r:gz")
    # the name of the top directory isn't always "package"
    return {
        member.name.split("/", 1)[1]: archive.extractfile(member).read()
        for member in archive.getmembers() if member.isfile()
    }


def copy(contents, names, directory):
    for name in names:
        source, _, target = name.partition(" -> ")
        target = target or source

        if source.endswith("/"):
            files = {
                target + f[len(source):]: data
                for f, data in contents.items() if f.startswith(source)
            }
        else:
            files = {target: contents[source]}

        if not files:
            sys.exit(f"{source} not found")

        for f, data in files.items():
            path = directory / f
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(data)


def main():
    target = ROOT / "third_party" / "js"
    shutil.rmtree(target, ignore_errors=True)

    for package, version, sha512, directory, names in LIBRARIES:
        copy(download(package, version, sha512), names, target / directory)
        print(package, version)


if __name__ == "__main__":
    main()
