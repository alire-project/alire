"""
Test that a tag longer than 15 characters is accepted, up to 20
"""

from drivers.alr import run_alr
from drivers.asserts import assert_substring


# "internationalization" is exactly 20 characters long, the maximum
p = run_alr("--format=TOML", "show", "hello_world")
assert_substring('tags = [\n"internationalization",\n]', p.out)

print('SUCCESS')
