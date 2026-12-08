#!/bin/bash
set -euo pipefail

blog_root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
exec bash "$blog_root/vendor/serve.sh" "$@"
