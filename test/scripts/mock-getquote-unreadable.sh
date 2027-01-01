#!/bin/sh
# Mock getquote script for issue #3356: prints lines that are not prices.
# Batch mode (--batch) is refused, so Ledger asks for one quote at a time.
#   NAQUOTE   prints a dated line whose price is N/A (does not parse)
#   BAREQUOTE prints a bare N/A (no price line at all)
#   AAPL      prints a normal price

SYMBOL="$1"

case "$SYMBOL" in
    --batch)
        exit 1
        ;;
    NAQUOTE)
        echo "2024/06/15 $SYMBOL N/A"
        ;;
    BAREQUOTE)
        echo "N/A"
        ;;
    *)
        echo "2024/06/15 $SYMBOL \$150.00"
        ;;
esac
