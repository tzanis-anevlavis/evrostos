# SPDX-License-Identifier: GPL-3.0-or-later
"""Replay the differential corpus through production encoding and reconstruction."""
import os
import subprocess
import sys

from lean_corpus import corpus

driver, lean = sys.argv[1:]
sources = "".join(source + "\n" for _, source, _ in corpus())
subprocess.run([driver], input=sources, text=True, timeout=120, check=True,
               env=dict(os.environ, EVROSTOS_LEAN_TRANSLATOR=lean))
