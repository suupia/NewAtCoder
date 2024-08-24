#!/bin/zsh

# Source the .zshrc file to load aliases and environment variables
source ~/.zshrc

function Test {
    local test_directory=$1
    local atcoder_url=$2
    local solved_file_extension=$3

    # Check if the test directory already exists
    if [[ -d $test_directory ]]; then
        echo "Test directory already exists. Skipping download."
    else
        # Download the test cases for the specific AtCoder problem
        oj dl -d $test_directory $atcoder_url
    fi

    if [[ $solved_file_extension == "cpp" ]]; then
        # Compile the C++ code using g++ with specified options and output directory
        # local compiler_options="-std=c++20 -g -Wall -Wextra -Wshadow -Wfloat-equal -Wno-char-subscripts -ftrapv -fno-omit-frame-pointer -fno-sanitize-recover -D_GLIBCXX_DEBUG -D_GLIBCXX_DEBUG_PEDANTIC -I /path/to/ac-library"
        local compiler_options="-std=c++20 -I ~/AtCoder -I ~/AtCoder/ac-library -D_DEBUG"
        local compiled_output="${solved_file_path%.*}.out"
        echo "Output executable path: $compiled_output"
        local command="clang++ $compiler_options -o $compiled_output $solved_file_path"

        # Execute the compilation command
        eval $command

        # Check if the compilation was successful
        if [[ $? -ne 0 ]]; then
            echo "Compilation failed."
            exit 1
        fi

        # Run tests using the compiled C++ executable
        oj t -c $compiled_output -d $test_directory --ignore-spaces
        local test_status=$?

        # Remove the compiled executable after testing
        rm -f $compiled_output
        return $test_status
    elif [[ $solved_file_extension == "py" ]]; then
        # Run tests using the provided Python script
        oj test -c "python3 $solved_file_path" -d $test_directory --ignore-spaces
        return $?
    elif [[ $solved_file_extension == "hs" ]]; then
        solved_file_dir=$(dirname "$solved_file_path")
        cd "$solved_file_dir" || { echo "Failed to change directory to $solved_file_dir"; return 1; } # ルートで実行すると Could not find module ‘Control.Monad.Primitive’などのエラーが出るため、ディレクトリを移動して実行する
        echo "Current directory: $(pwd)"
        oj test -c "stack runghc $solved_file_path" -d $test_directory --ignore-spaces
        return $?
    else
        echo "Unsupported file extension: $solved_file_extension"
        exit 1
    fi
}

function Submit {
    local atcoder_url=$1
    local solved_file_path=$2
    local solved_file_extension=$3

    if [[ $? -eq 0 ]]; then
        local result="OK"
    else
        local result="NG"
    fi

    echo "Result: $result"

    if [[ $result != "OK" ]]; then
        exit 1
    fi

    if [[ $solved_file_extension == "cpp" ]]; then
        local language_code=5001  # 5001 (C++ 20 (gcc 12.2))
    elif [[ $solved_file_extension == "py" ]]; then
        local language_code=5078  # 5078 (Python (PyPy 3.10-v7.3.12))
    elif [[ $solved_file_extension == "hs" ]]; then
        local language_code=5025  # 5025 (Haskell (GHC 9.4.5))
    else
        echo "Unsupported file extension: $solved_file_extension"
        exit 1
    fi

    oj s $atcoder_url $solved_file_path -y -l $language_code
}

#####################################################################

# Get the file path from the command line arguments
solved_file_path=$1  # Example: ./158/a_re.py
echo "solved_file_path: $solved_file_path"
is_submit=$2
echo "is_submit: $is_submit"

# Check if no arguments were provided
if [[ $# -eq 0 ]]; then
    echo "No arguments provided. Please specify a file path."
    exit 1
fi

# Split the file path to get components
file_path_components=("${(@s:/:)solved_file_path}")

# Get the problem_number and problem_alphabet from parent directories
problem_number=${file_path_components[-3]}
problem_alphabet=${file_path_components[-2]}
solved_file=${file_path_components[-1]}

echo "solved_file: $solved_file"
echo "problem_number: $problem_number"
echo "problem_alphabet: $problem_alphabet"

# Split the solved file to get name and extension
solved_file_components=("${(@s:.:)solved_file}")
solved_file_name=${solved_file_components[1]}  # Example: a_re
solved_file_extension=${solved_file_components[2]}  # Example: py

echo "solved_file_name: $solved_file_name"
echo "solved_file_extension: $solved_file_extension"

# Join the components to form the test directory path
test_directory="/${(j:/:)file_path_components[1,-2]}/test/$problem_alphabet/"
echo "test_directory: $test_directory"

atcoder_url="https://atcoder.jp/contests/abc$problem_number/tasks/abc${problem_number}_$problem_alphabet"
echo "atcoder_url: $atcoder_url"

if [[ $is_submit == "true" ]]; then
    Test $test_directory $atcoder_url $solved_file_extension
    if [[ $? -eq 0 ]]; then
        Submit $atcoder_url $solved_file_path $solved_file_extension
    fi
else
    Test $test_directory $atcoder_url $solved_file_extension
fi