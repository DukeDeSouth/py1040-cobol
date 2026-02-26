#!/bin/bash
set -e
echo "Compiling TAX1040.cob..."
cobc -x -free TAX1040.cob
echo "Running..."
./TAX1040
