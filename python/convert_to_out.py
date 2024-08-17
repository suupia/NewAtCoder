import os

def change_extension(folder_path):
    # フォルダ内のすべてのファイルを確認
    for filename in os.listdir(folder_path):
        # ファイルの完全なパスを取得
        old_file = os.path.join(folder_path, filename)

        # ファイルが.txtで終わるかどうかを確認
        if old_file.endswith('.txt'):
            # 新しいファイル名を作成（拡張子を.inに変更）
            new_file = old_file[:-4] + '.out'

            # ファイル名を変更
            os.rename(old_file, new_file)
            print(f'Renamed: {old_file} to {new_file}')

# ここにフォルダのパスを指定してください
folder_path = '/Users/koki/NewAtCoder/ABC/259/c/test/c/out'
change_extension(folder_path)