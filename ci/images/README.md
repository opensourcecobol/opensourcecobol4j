# CI images

The Linux test jobs of the CI (`test-all.yml`) run in container images that
have their packages already installed:

| Directory | Base | Image | Used by |
|---|---|---|---|
| `ubuntu-24.04/` | `ubuntu:24.04` | `ghcr.io/<owner>/opensourcecobol4j-ci:ubuntu-24.04-<hash>` | `test-all.yml` |
| `almalinux-9/` | `almalinux:9` | `ghcr.io/<owner>/opensourcecobol4j-ci:almalinux-9-<hash>` | `test-all.yml` |
| `amazonlinux-2023/` | `amazonlinux:2023` | `ghcr.io/<owner>/opensourcecobol4j-ci:amazonlinux-2023-<hash>` | `test-all.yml` |

Each directory has an `install-deps.sh`, the list of packages, and a
`Dockerfile` that runs it on the base image. To add a package, change
`install-deps.sh`; the next CI run builds the new image.

- `<hash>` is the SHA-256 of the files of the directory.
  `.github/workflows/ci-image.yml` uses the image with that tag in GitHub
  Container Registry, or builds and pushes it if there is none.
- `.github/workflows/ci-image-refresh.yml` rebuilds the images every day under
  the same tags, and then deletes the images that no branch uses and that were
  not pushed or rebuilt in the last 7 days.
- The jobs pull the image by its tag when they start. If a rerun fails to pull
  it (`manifest unknown`), rerun the whole run (`gh run rerun <run-id>`,
  without `--failed`): `ci-image` builds the image again.
- When there is no image and none can be pushed (a pull request from a fork),
  the jobs run on the base image and run `install-deps.sh` themselves.

---

# CI用のイメージ

CIのLinuxのテストジョブ(`test-all.yml`)は、パッケージをインストール済みの
コンテナイメージの中で動く:

| ディレクトリ | ベース | イメージ | 使うジョブ |
|---|---|---|---|
| `ubuntu-24.04/` | `ubuntu:24.04` | `ghcr.io/<owner>/opensourcecobol4j-ci:ubuntu-24.04-<hash>` | `test-all.yml` |
| `almalinux-9/` | `almalinux:9` | `ghcr.io/<owner>/opensourcecobol4j-ci:almalinux-9-<hash>` | `test-all.yml` |
| `amazonlinux-2023/` | `amazonlinux:2023` | `ghcr.io/<owner>/opensourcecobol4j-ci:amazonlinux-2023-<hash>` | `test-all.yml` |

各ディレクトリには、パッケージの一覧である`install-deps.sh`と、それをベースの
イメージで実行する`Dockerfile`がある。パッケージを追加するときは
`install-deps.sh`を変更する。次のCIの実行で新しいイメージが作られる。

- `<hash>`はディレクトリ内のファイルのSHA-256。`.github/workflows/ci-image.yml`が
  GitHub Container Registryにあるそのタグのイメージを使い、無ければビルドしてpushする。
- `.github/workflows/ci-image-refresh.yml`が毎日同じタグでイメージを作り直し、
  どのブランチも使わず、直近7日以内にpushも作り直しもされていないイメージを削除する。
- ジョブは開始時にタグでイメージをpullする。再実行でpullが失敗したら(`manifest unknown`)、
  `--failed`を付けずに`gh run rerun <run-id>`でrun全体を再実行する。`ci-image`がイメージを
  ビルドし直す。
- イメージが無く、pushもできないとき(forkからのpull requestなど)は、ジョブはベースの
  イメージで動き、`install-deps.sh`を自分で実行する。
