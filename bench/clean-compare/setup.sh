#!/bin/bash
# setup.sh DIR: install the pinned tools in DIR, a new folder. Needs Linux x86-64, Python 3.12, curl and a network. Every download
# has a checksum, here or in lock/, and a wrong one stops the script. No install script of a package runs.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
[ ! -e "$1" ] || { echo "$1 is there already" >&2; exit 1; }
mkdir -p "$1"; cd "$1"; T=$PWD
get() { # sha256, address, file
  curl -sSfL --proto '=https' -m 600 -o "$3" "$2"
  echo "$1  $3" | sha256sum -c --quiet || { echo "wrong checksum: $2" >&2; exit 1; }
}
mkdir -p dl node jdk js/node_modules/normalize-url jar gomod classes
get 382e7f8a496c242fcfa2063d23d7904cb5b0629a6cb059e26548f047511e41ae https://nodejs.org/dist/v26.15.1/node-v26.15.1-linux-x64.tar.xz dl/node.tar.xz
get 174b28eaedab04ef98bf14ee72d24122d14f66fcde618c76028b61d9f88fff91 https://go.dev/dl/go1.27.5.linux-amd64.tar.gz dl/go.tar.gz
get bb8a93f9ae6e7a693b2b721e85dbeff26ae1a77447985a8d7afcdd9c7cf6222e https://github.com/adoptium/temurin21-binaries/releases/download/jdk-21.0.13.1%2B2/OpenJDK21U-jdk_x64_linux_hotspot_21.0.13.1_2.tar.gz dl/jdk.tar.gz
get 5a08f47025d7d2502ca1434017098ba9ad26ab253cbfde8065aa4accc0d22afb https://files.pythonhosted.org/packages/81/58/267b69da183283de67d6f1567dca30b7725f556a5a96451a096e426097e4/pip-26.3.1-py3-none-any.whl dl/pip-26.3.1-py3-none-any.whl
get 0efb0e45b8e372cf574d948a8fd892785b9f6438adadbd439f509614a1be7f19 https://registry.npmjs.org/normalize-url/-/normalize-url-10.0.0.tgz dl/normalize-url.tgz
get ee239f90c2a4b38fe6951086135b578b90682331d7874d446cb882477a6e640d https://repo1.maven.org/maven2/com/github/crawler-commons/crawler-commons/1.6/crawler-commons-1.6.jar jar/crawler-commons.jar
get 7b751d952061954d5abfed7181c1f645d336091b679891591d63329c622eb832 https://repo1.maven.org/maven2/org/slf4j/slf4j-api/2.0.17/slf4j-api-2.0.17.jar jar/slf4j-api.jar
get 3716f83649ec66161a2edefd4f49df34d1dd1c51cdcf941996c6987260f0a829 https://repo1.maven.org/maven2/org/slf4j/slf4j-nop/2.0.17/slf4j-nop-2.0.17.jar jar/slf4j-nop.jar
get dd0ce1b55a3ed2080cb70f9c655850cda86c206862310009dcb5e5c95265a5e0 https://repo1.maven.org/maven2/com/google/code/gson/gson/2.13.2/gson-2.13.2.jar jar/gson.jar
tar xJf dl/node.tar.xz -C node --strip-components 1; tar xzf dl/go.tar.gz; tar xzf dl/jdk.tar.gz -C jdk --strip-components 1
tar xzf dl/normalize-url.tgz -C js/node_modules/normalize-url --strip-components 1
export PATH=$T/node/bin:$T/go/bin:$T/jdk/bin:$PATH GOPATH=$T/go-home GOTOOLCHAIN=local HOME=$T
python3 dl/pip-26.3.1-py3-none-any.whl/pip -q install --target py --only-binary :all: --no-deps --require-hashes -r "$here/lock/requirements.txt"
cp "$here"/lock/go.* "$here/run/main.go" gomod/; (cd gomod && go build -o ../purell .)
cp "$here/run/js.mjs" js/; javac -d classes -cp 'jar/*' "$here/run/Crawler.java"
rm -rf dl go-home go/pkg/tool/linux_amd64/{cover,vet,trace} 2>/dev/null || true
{ python3 -V; node -v; go version; java -version 2>&1 | head -1; ls py | grep dist-info; } | tee versions.txt
