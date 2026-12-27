{ lib, stdenv, sourcey, openapi-json, screenshots, nodejs, material-symbols, fira-sans, python3 }:

let
  materialSymbolsFont = "${material-symbols.webfont}/share/fonts/woff2/MaterialSymbolsOutlined[FILL,GRAD,opsz,wght].woff2";
  python = python3.withPackages (ps: [ ps.fonttools ps.brotli ]);
  firaSansFonts = [
    { name = "fira-sans-400.woff2"; source = "FiraSans-Regular.otf"; }
    { name = "fira-sans-400-italic.woff2"; source = "FiraSans-Italic.otf"; }
    { name = "fira-sans-500.woff2"; source = "FiraSans-Medium.otf"; }
    { name = "fira-sans-600.woff2"; source = "FiraSans-SemiBold.otf"; }
    { name = "fira-sans-700.woff2"; source = "FiraSans-Bold.otf"; }
    { name = "fira-sans-800.woff2"; source = "FiraSans-ExtraBold.otf"; }
  ];
in
stdenv.mkDerivation {
  pname = "docs";
  version = "1.0.0";

  src = ./.;

  buildInputs = [ sourcey nodejs python ];

  installPhase = ''
    rm -rf pages/screenshots
    cp -r ${screenshots} pages/screenshots
    node check-docs.mjs pages --screenshots-dir pages/screenshots
    cp ${openapi-json} pages/openapi.json
    python nav-icons.py "${materialSymbolsFont}" pages/stylesheets/extra.css
    sourcey build --config pages --output site --quiet
    cp ${openapi-json} site/openapi.json

    mkdir -p site/fonts
    ${lib.concatMapStringsSep "\n" (font: ''
      ${python}/bin/pyftsubset "${fira-sans}/share/fonts/opentype/${font.source}" \
        --output-file="site/fonts/${font.name}" \
        --flavor=woff2 \
        --unicodes="U+0000-024F,U+2000-206F,U+2190-21FF,U+2200-22FF,U+25A0-25FF,U+3000-303F,U+FB00-FB06" \
        --layout-features='*' \
        --no-hinting
    '') firaSansFonts}
    node transform.mjs site

    mv site $out
  '';
}
