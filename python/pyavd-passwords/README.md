<!--
  ~ Copyright (c) 2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

# pyavd-passwords

Rust-backed password hashing and encryption helpers for Python 3.11 or later.
This package has no Python dependencies and does not include AVD schema or validation tooling.

```bash
pip install pyavd-passwords
```

```python
from pyavd_passwords import cbc_decrypt, cbc_encrypt, cbc_verify, sha512_crypt, simple_7_decrypt, simple_7_encrypt
```

The public API exposes the same functions, arguments, return values, and exceptions as
`pyavd_utils.passwords`. Third-party packages that only need password helpers can replace
their `pyavd-utils` dependency with `pyavd-passwords` and update their imports.
`pyavd_utils.passwords` continues to re-export these functions for existing callers.

The helpers support EOS-compatible SHA512 crypt (5000 rounds), CBC TripleDES, and legacy
type-7 password obfuscation. Type-7 is insecure and should only be used for compatibility.

The native extension and its `_passwords` submodule are implementation details.
Type annotations and editor documentation are included with the package.

From the repository root, run the standalone tests with:

```bash
uv run --package pyavd-passwords --group pytest pytest python/pyavd-passwords/tests
```
