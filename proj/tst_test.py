from __future__ import annotations

import os
import tempfile
from pathlib import Path

import pytest

from proj.tst import ram_temp_base, ram_tempdir


def test_ram_temp_base_falls_back_when_shm_missing(
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  real_is_dir = Path.is_dir

  def fake_is_dir(self: Path) -> bool:
    if self == Path('/dev/shm'):
      return False
    return real_is_dir(self)

  monkeypatch.setattr(Path, 'is_dir', fake_is_dir)
  assert ram_temp_base() == Path(tempfile.gettempdir())


def test_ram_temp_base_falls_back_when_shm_unwritable(
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  real_access = os.access

  def fake_access(
    path: int | str | bytes | os.PathLike[str], mode: int
  ) -> bool:
    if path == Path('/dev/shm'):
      return False
    return real_access(path, mode)

  monkeypatch.setattr(os, 'access', fake_access)
  assert ram_temp_base() == Path(tempfile.gettempdir())


def test_ram_tempdir_creates_and_cleans_up_on_exit() -> None:
  with ram_tempdir(prefix='proj-tst-check-') as root:
    assert root.is_dir()
    assert root.parent == ram_temp_base()
    (root / 'item.txt').write_text('ok', encoding='utf-8')
  assert not root.exists()


def test_ram_tempdir_cleans_up_on_exception() -> None:
  captured: list[Path] = []
  with pytest.raises(RuntimeError, match='boom'):
    with ram_tempdir(prefix='proj-tst-err-') as root:
      captured.append(root)
      (root / 'item.txt').write_text('ok', encoding='utf-8')
      raise RuntimeError('boom')
  assert len(captured) == 1
  assert not captured[0].exists()
