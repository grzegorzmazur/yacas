"""Draws the logo: harmonics.ys gives the functions, this draws their contours.

    yacas harmonics.ys | python3 logo.py > ../_includes/logo.svg

Needs numpy and contourpy."""
import math
import sys

import contourpy
import numpy as np

R = 50          # radius of a ball
N = 241         # points of the grid in each direction
BANDS = 5       # between zero and the largest value
FILL = (0.24, 0.80)  # the part of a band which is coloured

# the balls of the logo: the left arm, then the stroke from the upper right end
CENTRES = [(109, 178), (159, 273), (217, 366),
           (459, 178), (401, 273), (342, 365), (280, 455), (220, 546), (108, 547)]

azimuth, elevation = math.radians(28), math.radians(24)
ca, sa, ce, se = math.cos(azimuth), math.sin(azimuth), math.cos(elevation), math.sin(elevation)
RIGHT, UP, TOWARDS = (-sa, ca, 0), (-se * ca, -se * sa, ce), (ce * ca, ce * sa, se)

u = np.linspace(-1.04, 1.04, N)
a, b = np.meshgrid(u, u)
r = np.maximum(1, np.hypot(a, b))      # beyond the edge, the value at the edge
c = np.sqrt(np.maximum(0, 1 - (a / r) ** 2 - (b / r) ** 2))
x, y, z = (a / r * RIGHT[i] + b / r * UP[i] + c * TOWARDS[i] for i in range(3))


def thin(points, tolerance=0.1):
    """Leaves out points which are close to the line between their neighbours."""
    if len(points) < 3:
        return points
    start, d = points[0], points[-1] - points[0]
    p = points - start
    length = math.hypot(*d)
    distance = np.abs(d[0] * p[:, 1] - d[1] * p[:, 0]) / length if length else np.hypot(*p.T)
    i = int(distance.argmax())
    if distance[i] < tolerance:
        return points[[0, -1]]
    return np.concatenate([thin(points[:i + 1], tolerance)[:-1], thin(points[i:], tolerance)])


def path(values, low, high, cx, cy):
    """The area where low <= values <= high, in tenths of a unit."""
    out = []
    lines = contourpy.contour_generator(u, u, values, fill_type="OuterOffset").filled(low, high)
    for points, offsets in zip(*lines):
        for i, j in zip(offsets, offsets[1:]):
            ring = thin(points[i:j] * (R, -R) + (cx, cy))
            ring = np.rint(ring * 10).astype(int)
            steps = [f"{p} {q}" for p, q in np.diff(ring, axis=0)[:-1] if p or q]
            if len(steps) > 1:
                out.append(f"M{ring[0][0]} {ring[0][1]}l" + " ".join(steps).replace(" -", "-") + "z")
    return "".join(out)


expressions = sys.stdin.read().strip().removesuffix("Quitting...").strip("{}").split(",")
assert len(expressions) == len(CENTRES)
print('<svg viewBox="52 121 465 479" role="img" aria-label="The logo of yacas: '
      'the letter Y made of nine balls, patterned with the contours of spherical harmonics">')
for i, (text, (cx, cy)) in enumerate(zip(expressions, CENTRES)):
    f = eval(text.replace("^", "**"), {"x": x, "y": y, "z": z}) * np.ones_like(x)
    print(f'<clipPath id="ball{i}"><circle cx="{cx}" cy="{cy}" r="{R}"/></clipPath>')
    print(f'<g clip-path="url(#ball{i})">', end="")
    if np.ptp(f) < 1e-9:
        print(f'<circle class="shell" cx="{cx}" cy="{cy}" r="{R}"/>', end="")
    else:
        f = f / np.abs(f).max()
        print(f'<circle class="bands" cx="{cx}" cy="{cy}" r="{R}"/>', end="")
        for sign, name in ((1, "shell"), (-1, "skin")):
            d = "".join(path(sign * f, (k + FILL[0]) / BANDS, (k + FILL[1]) / BANDS if k < BANDS - 1 else 2, cx, cy)
                        for k in range(BANDS))
            if d:
                print(f'<path class="{name}" transform="scale(.1)" fill-rule="evenodd" d="{d}"/>', end="")
    print("</g>")
    print(f'<circle class="edge" cx="{cx}" cy="{cy}" r="{R}"/>')
print("</svg>")
