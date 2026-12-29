{
  git,
  writeShellApplication,
}:

writeShellApplication {
  name = "git-code-maintenance";
  runtimeInputs = [
    git
  ];
  text = # sh
    ''
      shopt -s nullglob

      for repo in "$HOME"/Code/*/.git; do
        git -C "''${repo%/.git}" maintenance run \
          --task commit-graph \
          --task prefetch \
          --task loose-objects \
          --task incremental-repack \
          --task pack-refs \
          --task gc
      done
    '';
}
