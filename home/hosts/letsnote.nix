{ pkgs, ... }: {
  gtk = {
    enable = true;
    iconTheme = {
      name = "Papirus-Dark";
      package = pkgs.papirus-icon-theme;
    };
  };

  home.file."Pictures/wallpaper-catppuccin.png".source = ../config/wallpaper-catppuccin.png;

  home.pointerCursor = {
    enable = true;
    gtk.enable = true;
    name = "XCursor-Pro-Dark";
    package = pkgs.xcursor-pro;
    size = 24;
    x11.enable = true;
  };

  # デスクトップ環境のみで利用するパッケージ
  home.packages = with pkgs; [
    antigravity-cli
    brightnessctl
    cliphist
    dbeaver-bin
    firefox
    fuzzel # アプリケーションランチャー
    imv # 画像ビューワー
    iw
    libreoffice
    meld
    nemo
    networkmanagerapplet
    nwg-look # GTK ルック & フィール設定
    skktools
    sqlitebrowser
    swaybg # 壁紙管理
    swaylock # スクリーンロック
    tabularis # DB クライアントツール
    vivaldi
    vlc
    xdg-desktop-portal
    xfsprogs
    xwayland-satellite
    waybar
    waynaptics # overlay
    wl-clipboard
    zola # ブログ用
  ];

  # Wayland 用の Emacs を利用する
  my.emacs.package = pkgs.emacs31-pgtk;

  # Git の commit は PGP で署名する
  programs.git = {
    signing = {
      format = "openpgp";
      key = "13AE25E4589C708C675F119DBF8B73A1EDE8D8D7";
      signByDefault = true;
    };
  };
  programs.gpg.enable = true;
  services.gpg-agent = {
    defaultCacheTtl = 3600;
    enable = true;
    maxCacheTtl = 28800;
    pinentry.package = pkgs.pinentry-gnome3;
  };

  # デスクトップ通知
  services.mako = {
    enable = true;
    settings = {
      background-color = "#89b4fa";
      border-color = "#89b4fa";
      default-timeout = 10000;
      font = "BIZ UDPGothic 10";
      padding = 8;
      progress-color = "over #313244";
      text-color = "#1e1e2e";
      "urgency=high" = {
        background-color = "#fab387";
        border-color = "#fab387";
        text-color = "#1e1e2e";
      };
    };
  };

  services.xremap = {
    enable = true;
    withNiri = true;
    yamlConfig = builtins.readFile ../config/xremap/config.yml;
  };

  # swaybg は systemd のユーザーサービスで管理する
  systemd.user.services.swaybg = {
    Install = {
      WantedBy = [
        "graphical-session.target"
      ];
    };
    Service = {
      ExecStart = "${pkgs.swaybg}/bin/swaybg -m fill -i \"%h/Pictures/wallpaper-catppuccin.png\"";
      Restart = "on-failure";
    };
    Unit = {
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
      Requisite = [ "graphical-session.target" ];
    };
  };

  # waybar は systemd のユーザーサービスで管理する
  systemd.user.services.waybar = {
    Install = {
      WantedBy = [
        "graphical-session.target"
      ];
    };
    Service = {
      ExecStart = "${pkgs.waybar}/bin/waybar";
      Restart = "on-failure";
    };
    Unit = {
      After = [
        "graphical-session.target"
      ];
      PartOf = [ "graphical-session.target" ];
    };
  };

  # fuzzel
  xdg.configFile."fuzzel/fuzzel.ini".source = ../config/fuzzel/fuzzel.ini;
  xdg.configFile."fuzzel/catppuccin-mocha.ini".source = pkgs.catppuccin-fuzzel-blue;

  # niri
  xdg.configFile."niri/config.kdl".source = ../config/niri/config.kdl;

  # waybar
  xdg.configFile."waybar/config.jsonc".source = ../config/waybar/config.jsonc;
  xdg.configFile."waybar/style.css".source = ../config/waybar/style.css;
  xdg.configFile."waybar/mocha.css".source = pkgs.catppuccin-waybar;

  # 日本語のディレクトリは利用しない
  xdg.userDirs.enable = true;
}
