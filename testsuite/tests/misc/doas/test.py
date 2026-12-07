#!/usr/bin/env python3

from drivers.alr import run_alr
from drivers.asserts import assert_match
import subprocess
import os

path = subprocess.run(["which", "sudo"], capture_output=True, text=True).stdout

def disable_sudo():
    result = subprocess.run(["doas", "mv", path, f"{path}.disabled"], capture_output=True, text=True)

def enable_sudo():
    result = subprocess.run(["doas", "mv", f"{path}.disabled", path], capture_output=True, text=True)

disable_sudo()

# test if sudo is actually gone now
result = subprocess.run(["which", "doas"], capture_output=True, text=True)

run_alr("init", "test")

os.chdir("test")

# Since this is a docke based test it should use ubuntu for which this external exists
run_alr("with", "make")

enable_sudo()

print("SUCCESS")
