import platform
from setuptools import Extension, setup

try:
    from Cython.Build import cythonize
except ImportError as exc:
    raise RuntimeError("Cython is required to build Popper's C extensions") from exc


_accel_compile_args = ["-O3"]
if platform.machine().lower() in ("x86_64", "amd64"):
    _accel_compile_args.append("-mpopcnt")


setup(
    ext_modules=cythonize(
        [
            Extension(
                "popper._canonicalise_hash",
                ["popper/_canonicalise_hash.pyx"],
            ),
            Extension(
                "popper._once_query",
                ["popper/_once_query.pyx"],
            ),
            Extension(
                "popper._combiner_accel",
                ["popper/_combiner_accel.pyx"],
                extra_compile_args=_accel_compile_args,
            ),
        ],
        compiler_directives={"language_level": "3"},
    ),
)
