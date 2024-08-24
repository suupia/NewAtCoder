#!/bin/zsh

# Check if the number of arguments is correct
if [[ $# -ne 1 ]]; then
  echo "Usage: g++ <filename>"
  exit 1
fi

# Get the filename
filename=$1

# Execute the clang++ command
clang++ $filename -std=c++20 -I ~/AtCoder -I ~/AtCoder/ac-library -D_DEBUG

# Check if compilation was successful
if [[ $? -eq 0 ]]; then
  # Execute a.out
  ./a.out

  # Delete a.out file
  rm a.out
fi