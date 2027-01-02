"""Install an inspection kernelspec bound to an independently fingerprinted CLI."""

from __future__ import annotations

import argparse
import asyncio
import json
from pathlib import Path
import sys
import tempfile

from jupyter_client.kernelspec import KernelSpecManager

from . import __version__
from .bridge import EngineConfig, NativeInspector, NotebookRefusal


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    location = parser.add_mutually_exclusive_group(required=True)
    location.add_argument("--prefix", type=Path)
    location.add_argument("--user", action="store_true")
    parser.add_argument("--engine", required=True, type=Path)
    parser.add_argument("--engine-sha256", required=True,
                        help="Expected lowercase SHA-256 from independently verified native delivery evidence.")
    parser.add_argument("--replace", action="store_true", help="Explicitly replace an existing simlang-inspection kernelspec.")
    args = parser.parse_args(argv)
    try:
        config = EngineConfig(args.engine, args.engine_sha256)
        engine = asyncio.run(NativeInspector(config).probe())
        manager = KernelSpecManager()
        if args.prefix is not None:
            destination = args.prefix.resolve() / "share" / "jupyter" / "kernels" / "simlang-inspection"
        else:
            from jupyter_core.paths import jupyter_data_dir
            destination = Path(jupyter_data_dir()) / "kernels" / "simlang-inspection"
        if destination.exists() and not args.replace:
            raise NotebookRefusal("NB1_INSTALL_EXISTS", "The target kernelspec exists; use --replace only for an intentional replacement.")
        spec = {
            "argv": [sys.executable, "-m", "simlang_kernel", "-f", "{connection_file}"],
            "display_name": "SimLang (inspection only)", "language": "simlang",
            "interrupt_mode": "message",
            "env": {"SIMLANG_ENGINE": str(config.path), "SIMLANG_ENGINE_SHA256": config.sha256},
            "metadata": {"simlang": {"adapter_version": __version__, "purpose": "inspection",
                                     "qualified_engine": engine, "scientific_execution": False}},
        }
        with tempfile.TemporaryDirectory(prefix="simlang-kernelspec-") as directory:
            (Path(directory) / "kernel.json").write_text(json.dumps(spec, indent=2) + "\n", encoding="utf-8")
            installed = manager.install_kernel_spec(directory, kernel_name="simlang-inspection", user=args.user,
                                                    prefix=str(args.prefix.resolve()) if args.prefix is not None else None)
        print(json.dumps({"status": "installed", "kernel_name": "simlang-inspection", "path": installed,
                          "purpose": "inspection", "engine": engine}, indent=2))
        return 0
    except NotebookRefusal as error:
        print(json.dumps({"status": "refused", "code": error.code, "message": error.message}), file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
