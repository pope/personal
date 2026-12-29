{
  lib,
  openssh,
  rsync,
  stdenv,
  util-linux,
  writeShellApplication,
}:

writeShellApplication {
  name = "backup-git-repos";
  runtimeInputs = [
    openssh
    rsync
  ]
  ++ lib.optionals stdenv.hostPlatform.isLinux [
    util-linux
  ];
  text = # sh
    ''
      dest="/media/cyberia/code/git"

      # Access $dest first so systemd's automount brings up /media/cyberia,
      # then verify it is backed by an active NFS mount (not autofs or /)
      # before running rsync --delete.
      if [[ ! -d "$dest" ]]; then
        >&2 echo "Refusing to run: $dest is not accessible."
        exit 1
      fi
      ${lib.optionalString stdenv.hostPlatform.isLinux ''
        if ! findmnt -n -U -T "$dest" -t nfs,nfs4 >/dev/null 2>&1; then
          >&2 echo "Refusing to run: $dest is not on an active NFS mount."
          exit 1
        fi
      ''}

      rsync -zav --no-links --delete \
        root@shifteleven.com:/home/git/ \
        "$dest/"
    '';
}
