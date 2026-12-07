{
  lib,
  melpaBuild,
  writeText,
  gnulib,
  meta,
  src,
  rev,
  emacsPkgs,
  emacsSrcWithModule,
}:
melpaBuild {
  inherit src;
  inherit (meta) version;
  pname = meta.name;
  commit = rev;
  recipe = writeText "recipe" ''
    (${meta.name} :fetcher git :url "${meta.url}"
                  :files ("xattr-core.so" "xattr.el" "xattr-map.el"))
  '';
  packageRequires = lib.attrVals meta.deps emacsPkgs;
  EMACS_SRC = "${emacsSrcWithModule}";
  buildInputs = [gnulib];
  preBuild = "make";
}
