opensource COBOL 4Jへのコントリビュートを検討頂きありがとうございます。
下記にコントリビュートの手順を示します。

# Issues

opensource COBOL 4Jに関するトピックを投稿してください。ただし、英語か日本語での記載をお願いします。

# Pull Requests
CIはテストとコードの静的解析を実行します。
CIの静的解析はCとJavaのソースコードがそれぞれ[clang-format](https://clang.llvm.org/docs/ClangFormat.html) and [google-java-format](https://github.com/google/google-java-format)で整形されているか、
[PMD](https://pmd.github.io/)によるJavaソースコードの静的解析でエラーや警告が表示されないかをチェックします。

Pull Request提出時には、./formatを実行してリポジトリ内のコードをフォーマットしてください。

下記にそれぞれのツールのセットアップと使用方法を説明します。

## 開発環境のセットアップ

一貫した開発環境を確保するために、[Visual Studio Code with Dev Containers](https://code.visualstudio.com/docs/devcontainers/containers)の使用を強く推奨します。以下の手順に従って開発環境をセットアップしてください。

1. [Docker](https://www.docker.com/get-started)をインストールします。
1. [Visual Studio Code](https://code.visualstudio.com/)をインストールします。
1. Visual Studio Codeに[Remote - Containers](https://marketplace.visualstudio.com/items?itemName=ms-vscode-remote.remote-containers)拡張機能をインストールします。
1. リポジトリをクローンします。
1. Visual Studio Codeでリポジトリを開きます。
1. `Ctrl+Shift+P`を押して、`Dev Containers: Reopen in Container`を選択します。
1. DevContainerの起動とビルドが完了するまで待ちます。このプロセスは数分かかることがあります。
1. （オプション）`Ctrl+Shift+@`を押して、Visual Studio Codeの新しいターミナルを開きます。
1. （オプション）[gitの認証情報を設定](https://code.visualstudio.com/remote/advancedcontainers/sharing-git-credentials)します。


## テストの実行

CIはトップディレクトリの[`./test-all`](test-all)でLinux向けのテストを実行しています。手元のLinux環境でも同じテストを実行できます。
作業ツリーの内容(未コミットの変更を含む)を`.test-all/`以下に複製し、そこでShift_JIS版とUTF-8版のコンパイラをビルドして、選択したタスクを並列に実行します。そのため作業ツリーや`local/`には影響しません。

```
./test-all -l                            # タスクの一覧
./test-all 'test:sjis:run.*' 'nist:*:NC' # パターンに一致するタスクを実行
./test-all -x 'esql:*' -x 'pg:*'         # ESQLのテスト以外の全タスクを実行
./test-all -f 'test:sjis:*'              # 最初に失敗したタスクで止める
```

全タスクの実行には時間がかかるので、変更に関係するタスクを実行し、全体はCIに任せてください。オプションの一覧は`./test-all -h`を参照してください。
ログは`.test-all/logs/`に、失敗したautotestのスイートの詳細は`.test-all/tree-{sjis,utf8}/tests/<スイート>.dir/`に出力されます([tests/README_JP.md](tests/README_JP.md)を参照)。
ESQLのテスト(`esql:*`)にはPostgreSQLのサーバーバイナリ(`initdb`、`pg_ctl`)が、`test:utf8:cobol_utf8`には`nkf`が、`unit:libcobj`にはDockerが必要で、無い場合はスキップされます。

LinuxのCIジョブは[`ci/images/`](ci/images)から作るコンテナイメージの中で動きます。パッケージを追加するときはそこの`install-deps.sh`を変更してください。詳細は[ci/images/README.md](ci/images/README.md)を参照してください。

`test-all`を変更したときは、`bash ci-tests/test-all.test.sh`を実行し、変更した振る舞いのテストを追加してください。

## 静的解析の実行

> [!CAUTION]
> これらのツールの動作は他のオペレーティングシステムとは異なる場合があります。上記のVisual Studio Code with Dev Containersの環境でフォーマッタを実行することを推奨します。

### clang-formatとgoogle-java-format

opensource COBOL 4Jのトップディレクトリで`./format`を実行してください。
`./check-format`を実行することで、フォーマットが完了したかを確認できます。

### PMD

opensource COBOL 4Jのlibcobj/ディレクトリで下記のコマンドを実行してください。
```
./gradlew pmdMain
```
