from __future__ import annotations

import os
import shutil
import tempfile
from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path

_SHM_DIR = Path('/dev/shm')


def ram_temp_base() -> Path:
  if _SHM_DIR.is_dir() and os.access(_SHM_DIR, os.W_OK | os.X_OK):
    return _SHM_DIR
  return Path(tempfile.gettempdir())


@contextmanager
def ram_tempdir(prefix: str = 'proj-test-') -> Iterator[Path]:
  root = Path(tempfile.mkdtemp(prefix=prefix, dir=ram_temp_base()))
  try:
    yield root
  finally:
    if root.exists():
      shutil.rmtree(root)
