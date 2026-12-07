{
  runCommand,
  autoconf,
  gcc,
  ncurses,
  src,
}:
runCommand "emacs-src-with-module" {
  inherit src;
  nativeBuildInputs = [autoconf gcc ncurses];
} ''
  cp -r $src/* .
  chmod -R +w .
  ./autogen.sh
  ./configure --without-makeinfo --with-gnutls=no
  mkdir $out
  cp src/emacs-module.h $out/
''
