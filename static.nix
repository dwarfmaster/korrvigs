{
  runCommand,
  mathjax,
  imagemagick,
  fetchzip,
  fetchurl,
  fetchFromGitHub,
  gnused,
  theme ? {
    base00 = "#1d1f21";
    base01 = "#282a2e";
    base02 = "#373b41";
    base03 = "#969896";
    base04 = "#b4b7b4";
    base05 = "#c5c8c6";
    base06 = "#e0e0e0";
    base07 = "#ffffff";
    base08 = "#cc6666";
    base09 = "#de935f";
    base0A = "#f0c674";
    base0B = "#b5bd68";
    base0C = "#8abeb7";
    base0D = "#81a2be";
    base0E = "#b294bb";
    base0F = "#a3685a";
  },
}: let
  magick = "${imagemagick}/bin/magick";
  leaflet = fetchzip {
    url = "https://leafletjs-cdn.s3.amazonaws.com/content/leaflet/v1.9.4/leaflet.zip";
    sha256 = "0bjl1f911qdmnsrxl2jprnaz0sgkbm5dq4fqmh6mr6r90brnlf5x";
    stripRoot = false;
  };
  vis-network = fetchurl {
    url = "https://unpkg.com/vis-network@9.1.10/standalone/umd/vis-network.min.js";
    sha256 = "1dq8iyahkz3yv1019zz98qm6lbab1bsiwm2fyq9jvcvsvdxl6sx0";
  };
  vis-timeline = fetchurl {
    url = "https://unpkg.com/vis-timeline@7.7.4/standalone/umd/vis-timeline-graph2d.min.js";
    sha256 = "0k1xzb3rc3xkn9msgis9f1znkrwzrhmy4k7bmdlbraa6a7mil89x";
  };
  fuse = fetchurl {
    url = "https://cdn.jsdelivr.net/npm/fuse.js/dist/fuse.basic.min.js";
    sha256 = "1x96hgn2mqrkf97jvksylhr8lb4wbwh64z60mf9dkxmqsjj79chs";
  };
  ace = fetchFromGitHub {
    owner = "ajaxorg";
    repo = "ace-builds";
    rev = "da6219a75f73d63e2298c9b4c293793faf98e6d9";
    sha256 = "1pbfz7bqrpliwc2n0lzmssmpykh5qszvmfr6q149syvvdznklhd3";
  };
  photoswipe = fetchFromGitHub {
    owner = "dimsemenov";
    repo = "PhotoSwipe";
    rev = "d80c32a62b169e776ad1c983d1fcdc6eea8b48e0";
    sha256 = "1a2rfvid8iqsnq582myjbbz3mjavwy7566lgfbds0badzf9l5srm";
  };
  photoswipe-video = fetchFromGitHub {
    owner = "dimsemenov";
    repo = "photoswipe-video-plugin";
    rev = "5e32d6589df53df2887900bcd55267d72aee57a6";
    sha256 = "0l9rr3pb5mh7iv5m5d4b1x8qd26jr7nxzjwnqx4zk406bcqv672a";
  };
  fullcalendar = fetchurl {
    url = "https://cdn.jsdelivr.net/npm/fullcalendar@6.1.17/index.global.min.js";
    sha256 = "0x0hx6yazpp0qcqw103y14gr7pvd5r1g7638c6cpxa6yp3fimypr";
  };
  sed = "${gnused}/bin/sed";
  charis = fetchzip {
    url = "https://software.sil.org/downloads/r/charis/CharisSIL-6.200.zip";
    sha256 = "0yl0cjfnbgzjj0aa9gnimgfsp477qapz1avrdba5v5rzwyapb3mb";
    stripRoot = true;
  };
  popperjs = fetchurl {
    url = "https://unpkg.com/@popperjs/core@2";
    sha256 = "10l7js3vq14a7iznqig6rcg857wrdzqsh91bssp54qx80nsz84n2";
  };
  threepipe = fetchurl {
    url = "https://unpkg.com/threepipe@0.4.3";
    sha256 = "061yph3gx0gr0bziaf68vgrl4zag3kk26ph1igjvmzv9nrcin6fk";
  };
  json-viewer = fetchurl {
    url = "https://pfau-software.de/json-viewer/dist/iife/index.js";
    sha256 = "1b201pjr7b9d9w5cn379spk2mazrnwiwxxrj0qp9gpw4vbxd772p";
  };
  foliate-js = fetchFromGitHub {
    owner = "johnfactotum";
    repo = "foliate-js";
    rev = "6b11e1744346f60504b727984f7d42f0fef3ab54";
    sha256 = "025xq23w7y24jkhw2wj99sj06l6narcdarqp499zhw8xglnspmi3";
  };
in
  runCommand "korrvigs-static" {} ''
    mkdir -p $out

    mkdir -p $out/korrvigs
    chmod +w $out/korrvigs
    ln -s ${./ressources/js/actions.js} $out/korrvigs/actions.js
    ln -s ${./ressources/js/checkbox.js} $out/korrvigs/checkbox.js
    ln -s ${./ressources/js/code-menu.js} $out/korrvigs/code-menu.js
    ln -s ${./ressources/js/header-menu.js} $out/korrvigs/header-menu.js
    ln -s ${./ressources/js/header.js} $out/korrvigs/header.js
    ln -s ${./ressources/js/item.js} $out/korrvigs/item.js
    ln -s ${./ressources/js/mtdt.js} $out/korrvigs/mtdt.js
    ln -s ${./ressources/js/syn-menu.js} $out/korrvigs/syn-menu.js
    ln -s ${./ressources/js/syndicates.js} $out/korrvigs/syndicates.js
    chmod -w $out/korrvigs

    cp -r ${mathjax}/lib/node_modules/mathjax $out/mathjax
    cp -r ${leaflet} $out/leaflet
    cp -r ${foliate-js} $out/foliate
    chmod +w $out/foliate
    ln -s ${./ressources/js/foliate.js} $out/foliate/main.js
    chmod -w $out/foliate
    mkdir -p $out/vis
    cp ${vis-network} $out/vis/vis-network.min.js
    cp ${vis-timeline} $out/vis/vis-timeline-graph2d.min.js
    cp -r ${ace}/src-min $out/ace
    cp -r ${photoswipe}/dist $out/photoswipe
    cp -r ${photoswipe-video}/dist $out/photoswipe-video-plugin
    mkdir -p $out/fuse
    cp ${fuse} $out/fuse/fuse.js
    mkdir -p $out/fullcalendar
    cp -r ${fullcalendar} $out/fullcalendar/index.global.min.js
    mkdir -p $out/popperjs
    cp ${popperjs} $out/popperjs/popperjs.min.js
    mkdir -p $out/threepipe
    cp ${threepipe} $out/threepipe/threepipe.js
    ln -s ${./ressources/js/three-viewer.js} $out/threepipe/main.js
    cp ${./ressources/favicon.ico} $out/favicon.ico
    mkdir -p $out/andypf
    ln -s ${json-viewer} $out/andypf/json-viewer.js

    mkdir $out/icons
    ${sed} 's/stroke="#000000"/stroke="${theme.base09}"/' ${./ressources/icons/checkbox-todo.svg} > $out/icons/checkbox-todo.svg
    ${sed} 's/stroke="#000000"/stroke="${theme.base0A}"/' ${./ressources/icons/checkbox-important.svg} > $out/icons/checkbox-important.svg
    ${sed} 's/fill="#000000"/fill="${theme.base0E}"/' ${./ressources/icons/checkbox-ongoing.svg} > $out/icons/checkbox-ongoing.svg
    ${sed} 's/stroke="#000000"/stroke="${theme.base0D}"/' ${./ressources/icons/checkbox-blocked.svg} > $out/icons/checkbox-blocked.svg
    ${sed} 's/stroke="#000000"/stroke="${theme.base0B}"/' ${./ressources/icons/checkbox-done.svg} > $out/icons/checkbox-done.svg
    ${sed} 's/fill="#000000"/fill="${theme.base08}"/' ${./ressources/icons/checkbox-dont.svg} > $out/icons/checkbox-dont.svg
    ${sed} 's/fill="#0F0F0F"/fill="${theme.base01}"/' ${./ressources/icons/edit-save.svg} > $out/icons/edit-save.svg
    ${sed} 's/fill="#0D0D0D"/fill="${theme.base01}"/' ${./ressources/icons/edit-quit.svg} > $out/icons/edit-quit.svg

    ln -s ${./ressources/icons/file.png} $out/icons/file.png
    ln -s ${./ressources/icons/note.png} $out/icons/note.png
    ln -s ${./ressources/icons/link.png} $out/icons/link.png
    ln -s ${./ressources/icons/media.png} $out/icons/media.png
    ln -s ${./ressources/icons/share.png} $out/icons/share.png
    ln -s ${./ressources/icons/parent.png} $out/icons/parent.png
    ln -s ${./ressources/icons/remove.png} $out/icons/remove.png
    ln -s ${./ressources/icons/upload.png} $out/icons/upload.png
    ln -s ${./ressources/icons/eventsync.png} $out/icons/eventsync.png
    ln -s ${./ressources/icons/export.png} $out/icons/export.png
    ln -s ${./ressources/icons/open.png} $out/icons/open.png
    ln -s ${./ressources/icons/open-white.png} $out/icons/open-white.png
    ln -s ${./ressources/icons/collection.png} $out/icons/collection.png
    ln -s ${./ressources/icons/bib.png} $out/icons/bib.png
    ln -s ${./ressources/icons/downloads.png} $out/icons/downloads.png
    ln -s ${./ressources/icons/rss.png} $out/icons/rss.png
    ln -s ${./ressources/icons/title.png} $out/icons/title.png
    ln -s ${./ressources/icons/action.png} $out/icons/action.png
    ln -s ${./ressources/icons/update.png} $out/icons/update.png
    ln -s ${./ressources/icons/blog.png} $out/icons/blog.png
    ln -s ${./ressources/icons/complete.png} $out/icons/complete.png
    ln -s ${./ressources/icons/contacts.png} $out/icons/contacts.png
    ln -s ${./ressources/icons/files.png} $out/icons/files.png
    ${magick} ${./ressources/icons/birthday.png} -fill "${theme.base05}" -opaque black PNG32:- > $out/icons/birthday.png
    ${magick} ${./ressources/icons/scheduled.png} -fill "${theme.base05}" -opaque black PNG32:- > $out/icons/scheduled.png
    ${magick} ${./ressources/icons/deadline.png} -fill "${theme.base05}" -opaque black PNG32:- > $out/icons/deadline.png
    ${magick} ${./ressources/icons/calendar.png} -fill "${theme.base05}" -opaque black PNG32:- > $out/icons/calendar.png

    mkdir $out/platforms
    ln -s ${./ressources/icons/platforms/github.png} $out/platforms/github.png
    ln -s ${./ressources/icons/platforms/mail.png} $out/platforms/mail.png
    ln -s ${./ressources/icons/platforms/discord.png} $out/platforms/discord.png
    ln -s ${./ressources/icons/platforms/steam.png} $out/platforms/steam.png
    ln -s ${./ressources/icons/platforms/instagram.png} $out/platforms/instagram.png
    ln -s ${./ressources/icons/platforms/phone.png} $out/platforms/phone.png
    ln -s ${./ressources/icons/platforms/gitlab.png} $out/platforms/gitlab.png
    ln -s ${./ressources/icons/platforms/bluesky.png} $out/platforms/bluesky.png
    ln -s ${./ressources/icons/platforms/linkedin.png} $out/platforms/linkedin.png

    mkdir -p $out/font
    cp ${charis}/web/*.woff2 $out/font
    cp ${./ressources/hdrmap.hdr} $out/hdrmap.hdr
  ''
