#!/bin/sh
# Match the built feng executable against another engine with fastchess.
#
# Usage: scripts/match.sh OPPONENT_CMD [FASTCHESS_ARGS...]
#   e.g. scripts/match.sh gnuchessu
#
# Build feng first: qlot exec sbcl --eval (asdf:make :feng)
# feng honors go time controls with a per-move budget, so tc limits
# both engines.

set -e

opponent="${1:?usage: scripts/match.sh OPPONENT_CMD [fastchess args...]}"
shift

exec fastchess \
  -engine cmd=./feng name=feng \
  -engine cmd="$opponent" name="$opponent" \
  -each tc=10+0.1 -rounds 5 -concurrency 4 \
  "$@"
