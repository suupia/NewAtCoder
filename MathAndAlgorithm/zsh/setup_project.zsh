#!/bin/zsh

# 引数として問題番号（例:364）を受け取る
if [ -z "$1" ]; then
    echo "Usage: $0 <problem_number>"
    exit 1
fi

problem_number=$1

# スクリプトのディレクトリを取得
script_dir=$(dirname "$0")

# テンプレートプロジェクトの相対パス
template_project_path="$script_dir/../../999_Template"
echo "Template project path: $template_project_path"

# コピー先のパス
destination_project_path="$script_dir/../$problem_number"
echo "Destination project path: $destination_project_path"

# テンプレートプロジェクトをコピーする
cp -r "$template_project_path" "$destination_project_path"

echo "Project copied and renamed to ABC/$problem_number"
