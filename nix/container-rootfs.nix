{ pkgs, fakePi }:
pkgs.runCommand "home-agents-container-rootfs" { } ''
  mkdir -p $out/etc $out/bin $out/usr/lib $out/tmp $out/proc $out/sys $out/dev $out/run $out/var $out/workspace

  cat > $out/usr/lib/os-release <<EOF
  NAME="home-agents"
  ID=home-agents
  PRETTY_NAME="home-agents task container"
  EOF
  ln -s ../usr/lib/os-release $out/etc/os-release

  echo 'root:x:0:0:root:/root:/bin/bash' > $out/etc/passwd
  echo 'task:x:1000:1000:task:/workspace:/bin/bash' >> $out/etc/passwd
  echo 'root:x:0:' > $out/etc/group
  echo 'task:x:1000:' >> $out/etc/group

  ln -s ${pkgs.bashInteractive}/bin/bash $out/bin/bash
  ln -s ${pkgs.bashInteractive}/bin/sh $out/bin/sh
  for f in ${fakePi}/bin/* ${pkgs.coreutils}/bin/* ${pkgs.gnugrep}/bin/* ${pkgs.jq}/bin/* ${pkgs.util-linux}/bin/*; do
    ln -sf "$f" "$out/bin/$(basename "$f")"
  done
''
