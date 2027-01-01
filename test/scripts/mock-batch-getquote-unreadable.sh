#!/bin/sh
# Mock getquote script for issue #3356 with batch support.
# In batch mode NAQUOTE gets a dated line whose price is N/A, and every
# other symbol gets a normal price.  Single mode answers normally.

if [ "$1" = "--batch" ]; then
  shift
  shift
  for SYMBOL in "$@"; do
    case "$SYMBOL" in
      NAQUOTE)
        echo "2024/06/15 $SYMBOL N/A"
        ;;
      *)
        echo "2024/06/15 $SYMBOL \$150.00"
        ;;
    esac
  done
else
  echo "2024/06/15 $1 \$151.00"
fi
