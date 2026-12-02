pkgs:
let
  lib = pkgs.lib;
in
{ pname
, src
, testsDir
, packageRequires ? [ ]
, testFiles ? [ ]
, testInputs ? [ ]
, extraSiteFiles ? [ ]
, helpersFile ? null
}:
(pkgs.emacsPackages.trivialBuild {
  inherit pname src packageRequires;
  version = "0.1";
}).overrideAttrs (old: {
  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ testInputs;
  installPhase = ''
    runHook preInstall
    LISPDIR=$out/share/emacs/site-lisp
    install -d $LISPDIR
    install ${pname}.el ${pname}.elc $LISPDIR
    ${lib.concatMapStringsSep "\n    "
      (f: ''install ${f} ${lib.removeSuffix ".el" f}.elc $LISPDIR'')
      extraSiteFiles}
    runHook postInstall
  '';
  postBuild = (old.postBuild or "") + lib.optionalString (testFiles != [ ]) ''
    echo "==> Running ERT characterisation tests for ${pname}"
    deckmacs_tests_dir=$(mktemp -d)
    ${lib.optionalString (helpersFile != null) ''
      cp ${helpersFile} "$deckmacs_tests_dir/decknix-test-helpers.el"
    ''}
    ${lib.concatMapStringsSep "\n    "
      (f: ''cp ${testsDir + "/${f}"} "$deckmacs_tests_dir/${f}"'') testFiles}
    emacs -batch -Q \
      -L . \
      -L "$deckmacs_tests_dir" \
      -l ert \
      ${lib.concatMapStringsSep " \\\n      "
        (f: "-l ${lib.removeSuffix ".el" f}") testFiles} \
      -f ert-run-tests-batch-and-exit
    rm -rf "$deckmacs_tests_dir"
  '';
})
