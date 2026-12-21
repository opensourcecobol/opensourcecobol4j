makeコマンドを実行すると,下記のテストスクリプトが生成される

* cobj-idx
* cobol\_utf8
* command-line-options
* data-rep
* file-lock
* file-lock2
* i18n\_sjis
* i18n\_utf8
* jp-compat
* misc
* run
* syntax

例えば./command-line-options を実行すればコマンドラインオプションに関するテストが実行される.

## test-allでCIのテスト一式を実行する

トップディレクトリの`../test-all`は,LinuxのCIジョブが実行しているスクリプトである.
作業ツリーを`.test-all/`以下に複製し,そこでShift_JIS版とUTF-8版のコンパイラをビルドして,テストを並列に実行する.
詳細は[CONTRIBUTING_JP.md](../CONTRIBUTING_JP.md)の「テストの実行」を参照のこと.
このディレクトリのスイートはタスク`test:sjis:<スイート>`と`test:utf8:<スイート>`,ESQLのスイートは`esql:sjis:<スイート>`と`esql:utf8:esql-utf8`である.
長いスイートはテストの番号順に複数のタスクに分割される.たとえば`run`は`test:sjis:run.1`と`test:sjis:run.2`で,`'test:sjis:run.*'`でまとめて選べる.

```
cd ..
./test-all 'test:sjis:*'               # Shift_JIS版のコンパイラで全スイートを実行
./test-all test:utf8:run.1 'esql:*'    # タスクを名前かglobのパターンで選んで実行
```

失敗したテストの詳細は`.test-all/tree-{sjis,utf8}/tests/<スイート>.dir/`
(分割したスイートは`.test-all/tree-{sjis,utf8}/tests/<スイート>.pK/<スイート>.dir/`)に残る.
`esql:*`のタスクは専用のPostgreSQLサーバーを起動するので,PostgreSQLのサーバーバイナリ(`initdb`,`pg_ctl`)が必要だが,`embed_db_info.sh`の設定は不要である.
