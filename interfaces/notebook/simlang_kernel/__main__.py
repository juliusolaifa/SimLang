"""Launch the inspection kernel through the standard Jupyter application."""

from ipykernel.kernelapp import IPKernelApp

from .kernel import SimLangKernel


if __name__ == "__main__":
    IPKernelApp.launch_instance(kernel_class=SimLangKernel)
