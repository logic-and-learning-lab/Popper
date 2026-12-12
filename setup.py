from setuptools import Extension, setup

try:
    from Cython.Build import cythonize
except ImportError as exc:
    raise RuntimeError("Cython is required to build Popper's C extensions") from exc


setup(
    ext_modules=cythonize(
        [
            Extension(
                "popper._canonicalise_hash",
                ["popper/_canonicalise_hash.pyx"],
            ),
            Extension(
                "popper._combiner_accel",
                ["popper/_combiner_accel.pyx"],
                extra_compile_args=["-O3"],
            ),
        ],
        compiler_directives={"language_level": "3"},
    ),
)
