# Build a byte-compiled Elisp package and run its ERT test suite inside the Nix
# build (`postBuild`), so any failing test fails the derivation.
{ lib, trivialBuild }:
{ pname
, version ? "0.1.0"
, root ? null
, files ? [ ]
, src ? (lib.fileset.toSource { inherit root; fileset = lib.fileset.unions files; })
, packageRequires ? [ ]
, tests ? [ ]
, testInputs ? [ ]
, extraLoadPaths ? [ ]
}:
trivialBuild {
  inherit pname version src packageRequires;
  nativeBuildInputs = testInputs;
  postBuild = lib.optionalString (tests != [ ]) ''
    echo "==> Running ERT tests for ${pname}"
    tests_dir=$(mktemp -d)
    ${lib.concatMapStrings (t: ''cp ${t} "$tests_dir/${baseNameOf t}"
    '') tests}
    emacs -batch -Q -L . -L "$tests_dir" \
      ${lib.concatMapStringsSep " " (p: "-L ${p}") extraLoadPaths} \
      -l ert \
      ${lib.concatMapStringsSep " " (t: "-l ${lib.removeSuffix ".el" (baseNameOf t)}") tests} \
      -f ert-run-tests-batch-and-exit
    rm -rf "$tests_dir"
  '';
}
