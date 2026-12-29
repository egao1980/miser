#!/bin/sh
# release.sh -- Package a release of Miser for one platform and check it, as
# the build and release workflows do (.github/workflows/package.yml).
#
#   sh tools/release.sh platforms
#       Print the platforms that a release has a zip for.
#   sh tools/release.sh package PLATFORM VERSION ASSET-VERSION
#       With this platform's bare VM, build/miser-vm, the release world that
#       every platform shares, build/miser.mir, and ASDF ported to Miser,
#       build/libraries/miser-asdf/asdf.lisp (from sbcl --script
#       tools/libraries.lisp asdf), make build/miser-PLATFORM-ASSET-VERSION.zip
#       of the directory miser/: the miser executable, README.md, NOTICES,
#       the on-demand modules, including ASDF,
#       and toolkit/, which holds the bare VM and the world as cl.mir.
#       PLATFORM is linux-ARCH-glibc, linux-ARCH-musl, windows-ARCH-static,
#       windows-ARCH-ucrt (ARCH is x64 or arm64), or macos-arm64.
#       VERSION is the MISER_VERSION used to build the VM and world, such
#       as 0.1.0 or dev+1a2b3c4. ASSET-VERSION ends the zip's name and is
#       the release tag (v0.1.0) or the build name (dev-1a2b3c4).
#   sh tools/release.sh check ZIP VERSION
#       Unpack ZIP into build/check/ and check what it holds: run miser and the
#       bare VM, which must both report VERSION, load ASDF with
#       (require "asdf") and a system with it, and save an executable.
#   sh tools/release.sh notes REPOSITORY TAG ASSET-VERSION
#       Print the start of a release's notes: links to every platform's zip.
#
# Run from the repository's directory. On Windows, run under Git's sh.

set -eu

case "$(uname -s)" in
    Linux) host=linux exe= ;;
    Darwin) host=macos exe= ;;
    MINGW* | MSYS* | CYGWIN*) host=windows exe=.exe ;;
    *) host=unknown exe= ;;
esac

platforms="linux-x64-glibc linux-x64-musl linux-arm64-glibc linux-arm64-musl macos-arm64 \
windows-x64-static windows-x64-ucrt windows-arm64-static windows-arm64-ucrt"

die() {
    echo "release: $*" >&2
    exit 1
}

# Where output keeps a program's output until the program exits.
scratch=$(pwd)/build/release-output

# The output of a program, without the carriage returns of Windows. If the
# program fails, show its output and fail. A command substitution's failure
# stops this script only in an assignment, so the checks assign the output
# before they compare it.
output() {
    if "$@" > "$scratch"; then
        tr -d '\r' < "$scratch"
    else
        status=$?
        tr -d '\r' < "$scratch" >&2
        die "$* exited with status $status"
    fi
}

expect() {
    if [ "$1" != "$2" ]; then
        die "expected '$2' but got '$1'"
    fi
}

size() {
    wc -c < "$1" | tr -d ' '
}


# On Windows, the system's bsdtar makes, lists, and unpacks zips; its
# PowerShell 5.1's ZipFile separates names with backslashes. Elsewhere, zip
# and unzip do, or else Python's zipfile, which keeps the permissions of Unix
# files as zip does.
windows_tar() {
    "$(cygpath -u "$SYSTEMROOT")/System32/tar.exe" "$@"
}

zip_directory() {
    # zip_directory DIRECTORY ZIP: ZIP holds DIRECTORY's last component.
    rm -f "$2"
    target=$(pwd)/$2
    if [ "$host" = windows ]; then
        (cd "$(dirname "$1")" && windows_tar -a -c -f "$target" "$(basename "$1")")
    elif command -v zip > /dev/null 2>&1; then
        (cd "$(dirname "$1")" && zip -qrX "$target" "$(basename "$1")")
    else
        (cd "$(dirname "$1")" && python3 -m zipfile -c "$target" "$(basename "$1")")
    fi
}

zip_entries() {
    # zip_entries ZIP: the names in ZIP, one to a line.
    if [ "$host" = windows ]; then
        windows_tar -t -f "$1" | tr -d '\r'
    elif command -v unzip > /dev/null 2>&1; then
        unzip -Z1 "$1"
    else
        python3 -c 'import sys, zipfile; print("\n".join(zipfile.ZipFile(sys.argv[1]).namelist()))' "$1"
    fi
}

unzip_file() {
    # unzip_file ZIP DIRECTORY
    if [ "$host" = windows ]; then
        windows_tar -x -f "$1" -C "$2"
    elif command -v unzip > /dev/null 2>&1; then
        unzip -q "$1" -d "$2"
    else
        python3 - "$1" "$2" <<'EOF'
import os, sys, zipfile
with zipfile.ZipFile(sys.argv[1]) as archive:
    for info in archive.infolist():
        path = archive.extract(info, sys.argv[2])
        if info.external_attr >> 16:
            os.chmod(path, (info.external_attr >> 16) & 0o777)
EOF
    fi
}

readme() {
    # readme SYSTEM VERSION LIBC: the release's README.md, from
    # tools/release-readme.md, for SYSTEM and its choice of C runtime.
    case "$1" in
        linux) name=Linux ;;
        macos) name=macOS ;;
        windows) name=Windows ;;
    esac
    case "$1" in
        windows) run='.\miser' vm='toolkit\miser-vm.exe' world='toolkit\cl.mir' ;;
        *) run=./miser vm=toolkit/miser-vm world=toolkit/cl.mir ;;
    esac
    awk -v want="$1" -v libc="${3-}" '
        /^@comment/ { next }
        /^@if / { skipping = ($2 != want && $2 != libc); next }
        /^@end$/ { skipping = 0; next }
        !skipping { print }
    ' tools/release-readme.md \
        | sed -e "s|@VERSION@|$2|g" -e "s|@SYSTEM@|$name ($platform)|g" \
              -e "s|@MISER@|miser$exe|g" -e "s|@EXE@|$exe|g" -e "s|@VMFILE@|toolkit/miser-vm$exe|g" \
              -e "s|@RUN@|$(echo "$run" | sed 's/\\/\\\\/g')|g" \
              -e "s|@VM@|$(echo "$vm" | sed 's/\\/\\\\/g')|g" \
              -e "s|@WORLD@|$(echo "$world" | sed 's/\\/\\\\/g')|g"
}

package() {
    platform=$1
    case " $platforms " in
        *" $platform "*) ;;
        *) die "unknown platform $platform; the platforms are $platforms" ;;
    esac
    system=${platform%%-*}
    if [ "$system" != "$host" ]; then
        die "cannot package $platform on $host: a platform's own bare VM makes its miser"
    fi
    for file in build/miser-vm$exe build/miser.mir build/libraries/miser-asdf/asdf.lisp; do
        if [ ! -f "$file" ]; then die "$file is missing"; fi
    done
    zip=build/miser-$platform-$3.zip
    directory=build/package/miser
    rm -rf build/package
    mkdir -p "$directory/modules" "$directory/toolkit"
    cp build/miser-vm$exe "$directory/toolkit/miser-vm$exe"
    cp build/miser.mir "$directory/toolkit/cl.mir"
    cp NOTICES "$directory/"
    cp modules/miser-*.asd "$directory/modules/"
    ./build/miser-vm$exe build/miser.mir tools/build-executable.lisp \
        "$directory/miser$exe" build/miser.mir build/miser-vm$exe
    # UIOP decides at compile time which system it is on, so each platform
    # compiles ASDF itself.
    if ! "./$directory/miser$exe" \
           -e "(compile-file \"build/libraries/miser-asdf/asdf.lisp\" :output-file (merge-pathnames \"$directory/modules/asdf.tape\"))" \
           > build/package/asdf.log 2>&1 \
       || [ ! -f "$directory/modules/asdf.tape" ]; then
        cat build/package/asdf.log >&2
        die "cannot compile ASDF"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-gray.tape" \
           src/ext/miser-gray.lisp src/gray/streams.lisp \
           > build/package/gray.log 2>&1 \
       || [ ! -f "$directory/modules/miser-gray.tape" ]; then
        cat build/package/gray.log >&2
        die "cannot compile MISER-GRAY"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-thread.tape" \
           src/ext/miser-thread.lisp src/threads/threads.lisp \
           > build/package/thread.log 2>&1 \
       || [ ! -f "$directory/modules/miser-thread.tape" ]; then
        cat build/package/thread.log >&2
        die "cannot compile MISER-THREAD"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-fiber.tape" \
           src/ext/miser-fiber.lisp src/threads/fibers.lisp \
           > build/package/fiber.log 2>&1 \
       || [ ! -f "$directory/modules/miser-fiber.tape" ]; then
        cat build/package/fiber.log >&2
        die "cannot compile MISER-FIBER"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-concurrency.tape" \
           src/ext/miser-concurrency.lisp src/concurrency/mailbox.lisp \
           > build/package/concurrency.log 2>&1 \
       || [ ! -f "$directory/modules/miser-concurrency.tape" ]; then
        cat build/package/concurrency.log >&2
        die "cannot compile MISER-CONCURRENCY"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-prof.tape" \
           modules/miser-prof.lisp > build/package/prof.log 2>&1 \
       || [ ! -f "$directory/modules/miser-prof.tape" ]; then
        cat build/package/prof.log >&2
        die "cannot compile MISER-PROF"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-deflate.tape" \
           modules/miser-deflate.lisp > build/package/deflate.log 2>&1 \
       || [ ! -f "$directory/modules/miser-deflate.tape" ]; then
        cat build/package/deflate.log >&2
        die "cannot compile MISER-DEFLATE"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-ffi.tape" \
           src/ext/miser-ffi.lisp src/ext/ffi.lisp \
           > build/package/ffi.log 2>&1 \
       || [ ! -f "$directory/modules/miser-ffi.tape" ]; then
        cat build/package/ffi.log >&2
        die "cannot compile MISER-FFI"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-socket.tape" \
           src/ext/miser-socket.lisp src/sockets/conditions.lisp \
           src/sockets/addresses.lisp src/sockets/sockets.lisp \
           > build/package/socket.log 2>&1 \
       || [ ! -f "$directory/modules/miser-socket.tape" ]; then
        cat build/package/socket.log >&2
        die "cannot compile MISER-SOCKET"
    fi
    if ! "./$directory/miser$exe" tools/build-module.lisp "$directory/modules/miser-term.tape" \
           src/ext/miser-term.lisp src/term/term.lisp \
           > build/package/term.log 2>&1 \
       || [ ! -f "$directory/modules/miser-term.tape" ]; then
        cat build/package/term.log >&2
        die "cannot compile MISER-TERM"
    fi
    case "$platform" in
        linux-*-musl) libc=musl ;;
        linux-*-glibc) libc=glibc ;;
        windows-*-ucrt) libc=ucrt ;;
        windows-*-static) libc=static-crt ;;
        *) libc= ;;
    esac
    readme "$system" "$2" "$libc" > "$directory/README.md"
    if [ ! -s "$directory/README.md" ]; then die "cannot write README.md"; fi
    zip_directory "$directory" "$zip"
    echo "wrote $zip"
    line="| $platform | $(size "$zip") | $(size "$directory/miser$exe") | $(size "$directory/toolkit/miser-vm$exe") | $(size "$directory/toolkit/cl.mir") | $(size "$directory/modules/asdf.tape") |"
    echo "$line"
    if [ -n "${GITHUB_STEP_SUMMARY-}" ]; then
        {
            echo "| Platform | Zip | miser | toolkit/miser-vm | toolkit/cl.mir | modules/asdf.tape |"
            echo "|---|---:|---:|---:|---:|---:|"
            echo "$line"
        } >> "$GITHUB_STEP_SUMMARY"
    fi
}

check() {
    zip=$1
    version=$2
    rm -rf build/check
    mkdir -p build/check
    miser=build/check/miser
    expected="NOTICES README.md miser$exe modules/asdf.tape "
    for module in miser-concurrency miser-deflate miser-ffi miser-fiber miser-gray miser-prof miser-socket miser-term miser-thread; do
        expected="${expected}modules/$module.asd modules/$module.tape "
    done
    expected="${expected}toolkit/cl.mir toolkit/miser-vm$exe "
    entries=$(zip_entries "$zip")
    case "$entries" in
        *\\*) die "$zip separates names with backslashes: $entries" ;;
    esac
    found=$(echo "$entries" | grep -v '/$' | LC_ALL=C sort | tr '\n' ' ')
    expect "$found" "$(for file in $expected; do printf 'miser/%s ' "$file"; done)"
    unzip_file "$zip" build/check
    found=$(cd "$miser" && find . -type f | sed 's|^\./||' | LC_ALL=C sort | tr '\n' ' ')
    expect "$found" "$expected"

    # From the directory that holds it, and from another.
    got=$(cd "$miser" && output ./miser$exe --version)
    expect "$got" "miser $version"
    got=$(cd "$miser" && output ./toolkit/miser-vm$exe --version)
    expect "$got" "miser $version"
    got=$(printf '(* 6 7)\n' | (cd "$miser" && output ./miser$exe))
    expect "$got" 42
    got=$(printf '(+ 1 2)\n' | (cd "$miser" && output ./toolkit/miser-vm$exe toolkit/cl.mir))
    expect "$got" 3
    got=$(printf '(+ 4 5)\n' | (cd build/check && output ./miser/toolkit/miser-vm$exe miser/toolkit/cl.mir))
    expect "$got" 9

    got=$(cd build/check && output ./miser/miser$exe -e '(princ (+ 5 6))')
    expect "$got" 11

    "./$miser/miser$exe" tests/profiler.lisp
    "./$miser/miser$exe" tests/deflate.lisp

    # (require "asdf") loads modules/asdf.tape, next to the executable, and
    # ASDF builds a system that depends on shipped modules, from another directory.
    mkdir -p build/check/system
    cat > build/check/system/hello.asd <<'EOF'
(asdf:defsystem "hello"
  :depends-on ("miser-concurrency" "miser-deflate" "miser-ffi" "miser-fiber"
               "miser-gray" "miser-prof" "miser-socket" "miser-term")
  :components ((:file "hello")))
EOF
    cat > build/check/system/hello.lisp <<'EOF'
(defpackage #:hello (:use #:cl) (:export #:greet))
(in-package #:hello)
(defun greet ()
  (let ((mb (miser-concurrency:make-mailbox :name "hello")))
    (miser-concurrency:send-message mb 7)
    (assert (= 7 (miser-concurrency:receive-message-no-hang mb))))
  (assert (equalp #(42) (miser-deflate:inflate (miser-deflate:deflate #(42)))))
  (assert (= 4 (miser-ffi:foreign-type-size ':int32)))
  (assert (fboundp 'miser-fiber:make-fiber))
  (assert (typep (make-instance 'miser-gray:fundamental-stream) 'stream))
  (assert (fboundp 'miser-prof:make-recording))
  (assert (= 42 (miser-thread:join-thread (miser-thread:make-thread (lambda () 42)))))
  (assert (string= "127.0.0.1" (miser-socket:format-address
                                (miser-socket:parse-address "127.0.0.1"))))
  (assert (= 2 (miser-term:char-display-width (code-char #x4E2D))))
  (format t "~&Hello from ASDF ~A!~%" (asdf:asdf-version)))
EOF
    if ! transcript=$(cd build/check/system \
                          && output ../miser/miser$exe -e '(require "asdf")' \
                                    -e '(asdf:initialize-source-registry (quote (:source-registry :ignore-inherited-configuration)))' \
                                    -e '(asdf:load-asd (truename "hello.asd"))' \
                                    -e '(asdf:load-system "hello")' \
                                    -e '(assert (asdf:component-loaded-p "miser-thread"))' \
                                    -e '(assert (null (require "miser-socket")))' \
                                    -e '(hello:greet)' 2>&1) \
       || [ "$(echo "$transcript" | tail -n 1)" != "Hello from ASDF 3.3.7!" ]; then
        echo "$transcript" >&2
        die "(require \"asdf\") and ASDF did not load the system hello"
    fi

    # The bare VM, which has no modules/ next to it, loads tapes by name.
    got=$(cd "$miser" && output ./toolkit/miser-vm$exe toolkit/cl.mir \
              -e '(load "modules/asdf.tape")' -e '(princ (asdf:asdf-version))')
    expect "$got" 3.3.7

    # On-demand Miser modules load via (require ...) next to the executable.
    got=$(cd build/check && output ./miser/miser$exe -e '(require "miser-gray")' \
              -e '(princ (typep (make-instance (quote miser-gray:fundamental-stream)) (quote stream)))')
    expect "$got" T
    got=$(cd build/check && output ./miser/miser$exe -e '(require "miser-thread")' \
              -e '(princ (miser-thread:join-thread (miser-thread:make-thread (lambda () 42))))')
    expect "$got" 42
    got=$(cd build/check && output ./miser/miser$exe -e '(require "miser-fiber")' \
              -e '(princ (miser-fiber:with-fiber-thread () (miser-fiber:with-fiber (f (lambda () 42)) (miser-fiber:join-fiber f))))')
    expect "$got" 42
    got=$(cd build/check && output ./miser/miser$exe -e '(require "miser-concurrency")' \
              -e '(let ((mb (miser-concurrency:make-mailbox))) (miser-concurrency:send-message mb 9) (princ (miser-concurrency:receive-message-no-hang mb)))')
    expect "$got" 9
    got=$(cd build/check && output ./miser/miser$exe -e '(require "miser-ffi")' \
              -e '(princ (miser-ffi:foreign-type-size :int32))')
    expect "$got" 4
    got=$(cd "$miser" && output ./toolkit/miser-vm$exe toolkit/cl.mir \
              -e '(load "modules/miser-ffi.tape")' -e '(princ (miser-ffi:foreign-type-size :int32))')
    expect "$got" 4
    socket_check='(progn (assert (null (require "miser-socket"))) (assert (null (require "MISER-SOCKET"))) (assert (miser-ext:package-locked-p "MISER-SOCKET")) (miser-socket:with-socket (u (miser-socket:udp-open)) (assert (miser-socket:socket-open-p u))) (princ (miser-socket:format-address (miser-socket:parse-address "127.0.0.1"))))'
    got=$(cd build/check && output ./miser/miser$exe \
              -e '(require :miser-socket)' -e "$socket_check")
    expect "$got" 127.0.0.1
    got=$(cd "$miser" && output ./toolkit/miser-vm$exe toolkit/cl.mir \
              -e '(load "modules/miser-socket.tape")' -e "$socket_check")
    expect "$got" 127.0.0.1

    # The executable saves a program, which runs.
    (cd build/check && output ./miser/miser$exe -e '(defun main () (write-line "Hello, world!"))' \
                                               -e "(miser-exe:save-executable \"hello$exe\" :toplevel 'main :level 3)") > /dev/null
    got=$(output ./build/check/hello$exe)
    expect "$got" "Hello, world!"
    if [ "$host" = macos ]; then
        codesign --verify --strict --verbose=2 "$miser/miser" "$miser/toolkit/miser-vm" build/check/hello
    fi
    rm -f "$scratch"
    echo "checked $zip"
}

notes() {
    url="https://github.com/$1/releases/download/$2"
    cat <<EOF
## Quick Download Links

|         | x64 | ARM64 |
| ---     | --- | ---   |
| Linux (glibc 2.17 or later) | [.zip]($url/miser-linux-x64-glibc-$3.zip) | [.zip]($url/miser-linux-arm64-glibc-$3.zip) |
| Linux (static musl) | [.zip]($url/miser-linux-x64-musl-$3.zip) | [.zip]($url/miser-linux-arm64-musl-$3.zip) |
| macOS   | — | [.zip]($url/miser-macos-arm64-$3.zip) |
| Windows (static CRT) | [.zip]($url/miser-windows-x64-static-$3.zip) | [.zip]($url/miser-windows-arm64-static-$3.zip) |
| Windows (system UCRT) | [.zip]($url/miser-windows-x64-ucrt-$3.zip) | [.zip]($url/miser-windows-arm64-ucrt-$3.zip) |

## Release notes

EOF
}

case "${1-}" in
    package) [ $# -eq 4 ] || die "usage: release.sh package PLATFORM VERSION ASSET-VERSION"; package "$2" "$3" "$4" ;;
    check) [ $# -eq 3 ] || die "usage: release.sh check ZIP VERSION"; check "$2" "$3" ;;
    notes) [ $# -eq 4 ] || die "usage: release.sh notes REPOSITORY TAG ASSET-VERSION"; notes "$2" "$3" "$4" ;;
    platforms) echo "$platforms" ;;
    *) die "usage: release.sh platforms | package PLATFORM VERSION ASSET-VERSION | check ZIP VERSION | notes REPOSITORY TAG ASSET-VERSION" ;;
esac
