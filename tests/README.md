Execute make command to generate the following test scripts.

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

For example, execute ./command-line-options in order to run command-line-options test.

## Running the CI test set with test-all

`../test-all` (in the top directory) is the script the Linux CI jobs run. It
copies the work tree to `.test-all/`, builds the Shift_JIS and UTF-8 compilers
there and runs the tests in parallel; see the "Run tests" section of
[CONTRIBUTING.md](../CONTRIBUTING.md). The suites of this directory are the
tasks `test:sjis:<suite>` and `test:utf8:<suite>`, and the ESQL suites are
`esql:sjis:<suite>` and `esql:utf8:esql-utf8`. Long suites are split by test
number into several tasks: `run` is `test:sjis:run.1` and `test:sjis:run.2`,
selected together with `'test:sjis:run.*'`.

```
cd ..
./test-all 'test:sjis:*'               # all suites with the Shift_JIS compiler
./test-all test:utf8:run.1 'esql:*'    # select tasks by name or glob pattern
```

The details of failed test groups stay in
`.test-all/tree-{sjis,utf8}/tests/<suite>.dir/`
(`.test-all/tree-{sjis,utf8}/tests/<suite>.pK/<suite>.dir/` for a split suite).
The `esql:*` tasks start their own PostgreSQL server, so they need the
PostgreSQL server binaries (`initdb`, `pg_ctl`) but no `embed_db_info.sh` setup.
