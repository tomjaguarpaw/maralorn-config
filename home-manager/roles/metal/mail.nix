{
  lib,
  config,
  pkgs,
  mylib,
  ...
}:
let
  inherit (pkgs.privateValue "mail/me")
    gpg
    name
    alternates
    ;
  sync = "PATH=${lib.makeBinPath [ pkgs.coreutils ]}:$PATH ${lib.getExe' pkgs.isync "mbsync"}";
  quick-mail-sync = pkgs.writeShellScriptBin "quick-mail-sync" ''
    ${lib.getExe' pkgs.coreutils "mkdir"} -p ~/.cache/mutt
    ${sync} hera:INBOX hera:Code hera:HS hera:Move/todo hera:Move/readlater hera:Junk heilmann-inbox
    ${
      if config.myOptions.hostName == "athene" then
        lib.getExe' pkgs.vikunja-tools "vikunja-mail-import"
      else
        ""
    }
    ${lib.getExe pkgs.notmuch} new
  '';
  unsubscribe-github = pkgs.writeShellScript "unsubscribe-github" ''
    mshow -N -h "list-unsubscribe" -q - | rg 'https://github.com/notifications/unsubscribe/one-click/[A-Z0-9=]+' -o | (read url;  curl -d List-Unsubscribe=One-Click -L "$url")
  '';
  maildir = config.accounts.email.maildirBasePath;
  mail =
    let
      mail = param: "neomutt ${param}; notmuch new --quiet";
    in
    pkgs.writeShellScriptBin "mail" ''
      work_mode=$((curl -m2 -s -H "Authorization: Bearer $(cat /run/agenix/home-assistant-token | tr -d "\\n" )" "https://home.maralorn.de/api/states/input_select.working" || echo '{"state":"Verfügbar"}') | jq -r .state)
      mode="$(cat ~/.mode 2>/dev/null || echo Normal)"

      case $mode$work_mode in
        DND*) ${mail ""};;
        NormalUrlaub) ${mail "-f \"notmuch://?query=tag:unread and folder:/hera/Inbox|/Code/\""};;
        NormalVerfügbar) ${mail "-f \"notmuch://?query=tag:unread and folder://Inbox|/Code/\""};;
        NormalArbeitend) ${mail "-f \"notmuch://?query=tag:unread and folder://Inbox|/Code|/HS/\""};;
        SortUrlaub) ${mail "-f \"notmuch://?query=folder:/hera/Inbox|/Code/\""};;
        SortVerfügbar) ${mail "-f \"notmuch://?query=folder://Inbox|/Code/\""};;
        SortArbeitend) ${mail "-f \"notmuch://?query=folder://Inbox|/Code|/HS/\""};;
      esac
    '';
in
{
  services = {
    mbsync = {
      enable = true;
      frequency = "*:0/30";
      verbose = false;
    };
    imapnotify.enable = true;
  };
  systemd.user.timers.mbsync.Timer.RandomizedDelaySec = "10m";

  accounts.email.accounts = lib.recursiveUpdate (pkgs.privateValue "mail/accounts") {
    hera = {
      passwordCommand = "${pkgs.coreutils}/bin/cat /run/agenix/mail-password";
      imapnotify.onNotify = lib.getExe quick-mail-sync;
      imapnotify.extraConfig.onDeletedMail = lib.getExe quick-mail-sync;
    };
    heilmann = {
      passwordCommand = "${pkgs.coreutils}/bin/cat /run/agenix/heilmann-mail-password";
      imapnotify.onNotify = lib.getExe quick-mail-sync;
      imapnotify.extraConfig.onDeletedMail = lib.getExe quick-mail-sync;
    };
  };

  systemd.user.services =
    let
      hasImapHost = _name: account: account.imap != null;
      mkWatchService =
        name: _account:
        let
          watchedFolders = [
            "Inbox"
          ]
          ++ lib.optionals (name == "hera") [
            "HS"
            "Code"
          ];
        in
        {
          name = "watch-${name}-maildir";
          value = {
            Unit.Description = "Watch maildir for changes for account ${name}";
            Service = {
              ExecStart = toString (
                pkgs.writeShellScript "watch-${name}-maildir" ''
                  if [[ -d ${maildir}/${name}/Inbox ]]; then
                    while ${pkgs.coreutils}/bin/sleep 1s; do
                      ${lib.getExe quick-mail-sync}
                      ${pkgs.inotify-tools}/bin/inotifywait -e move,create,delete -r ${
                        lib.concatMapStringsSep " " (folder: "${maildir}/${name}/${folder}") watchedFolders
                      } --exclude "\.lock"
                    done
                  fi
                ''
              );
            };
            Install.WantedBy = [ "default.target" ];
          };
        };
    in
    lib.mapAttrs' mkWatchService (lib.filterAttrs hasImapHost config.accounts.email.accounts)
    // {
      mbsync =
        let
          restartSec = 30;
        in
        {
          Service = {
            Environment = "PATH=${lib.makeBinPath [ pkgs.coreutils ]}";
            Restart = "on-failure";
            RestartSec = restartSec;
          };
          Unit.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
        };
    };

  programs = {
    msmtp.enable = true;
    mbsync.enable = true;
    neomutt.enable = true;
    notmuch = {
      enable = true;
      hooks.postInsert = ''
        ${pkgs.notmuch}/bin/notmuch tag +deleted -- "folder:/Trash/ (not tag:deleted)"
        ${pkgs.notmuch}/bin/notmuch tag -deleted -- "(not folder:/Trash/) tag:deleted"
        ${pkgs.notmuch}/bin/notmuch tag +spam -- "folder:/Junk|Spam|SPAM/ (not tag:spam)"
        ${pkgs.notmuch}/bin/notmuch tag -spam -- "(not folder:/Junk|Spam|SPAM/) tag:spam"
      '';
      new = {
        tags = [ ];
        ignore = [
          ".isyncuidmap.db"
          ".mbsyncstate.lock"
        ];
      };
      maildir.synchronizeFlags = true;
    };
  };

  home = {
    packages = [
      quick-mail-sync
      mail
    ];
    file =
      let
        mutt_alternates = "@maralorn.de " + (builtins.concatStringsSep " " alternates);
        show-sidebar = pkgs.writeText "show-sidebar" ''
          set sidebar_visible=yes
          bind index <up> sidebar-prev
          bind index <down> sidebar-next
          bind index <pageup> sidebar-page-up
          bind index <pagedown> sidebar-page-down
          bind index <space> sidebar-open
          bind index <return> sidebar-open
          bind index <enter> sidebar-open
        '';
        hide-sidebar = pkgs.writeText "hide-sidebar" ''
          set sidebar_visible=no
          bind index <up> previous-undeleted
          bind index <down> next-undeleted
          bind index <pageup> previous-page
          bind index <pagedown> next-page
          bind index <space> display-message
          bind index <return> display-message
          bind index <enter> display-message
        '';
        mailcap = pkgs.writeText "mailcap" ''
          text/html; ${pkgs.lynx}/bin/lynx -assume_charset=%{charset} -display_charset=utf-8 -collapse_br_tags -dump %s; nametemplate=%s.html; copiousoutput
          application/*; ${pkgs.xdg-utils}/bin/xdg-open %s > /dev/null
          image/*; ${pkgs.xdg-utils}/bin/xdg-open %s > /dev/null
          video/*; ${pkgs.xdg-utils}/bin/xdg-open %s > /dev/null
          audio/*; ${pkgs.xdg-utils}/bin/xdg-open %s > /dev/null
        '';
        # See: https://unix.stackexchange.com/questions/44358/mutt-mark-as-read-and-delete
        move-message-folder-hook = account: key: dir: ''
          folder-hook ${account} "macro index ${key} \":set confirmappend=no resolve=no\n<tag-thread><clear-flag>N<save-message>=${account}/${dir}\n:set confirmappend=yes resolve=yes\n<next-undeleted>\" \"move message to ${account}/${dir}\""
          folder-hook ${account} "macro pager ${key} \":set confirmappend=no resolve=no\n<clear-flag>N<save-message>=${account}/${dir}\n:set confirmappend=yes resolve=yes\n<next-undeleted>\" \"move message to ${account}/${dir}\""
        '';
        move-message-macro = account: key: dir: ''
          macro index ${key} ":set confirmappend=no resolve=no\n<tag-thread><clear-flag>N<save-message>=${account}/${dir}\n:set confirmappend=yes resolve=yes\n<next-undeleted>" "move message to ${account}/${dir}"
          macro pager ${key} ":set confirmappend=no resolve=no\n<clear-flag>N<save-message>=${account}/${dir}\n:set confirmappend=yes resolve=yes\n<next-undeleted>" "move message to ${account}/${dir}"
        '';
      in
      {
        ".neomuttrc".text = ''
          set editor = "$EDITOR"
          set auto_tag = yes
          alternative_order text/html text/plain
          auto_view text/*
          auto_view message/*
          set wait_key = false
          color normal default default

          macro index,pager u '<pipe-message>${unsubscribe-github}<return>a'
          ${move-message-macro "hera" "a" "Archiv/unsortiert"}
          ${move-message-macro "hera" "s" "Junk"}
          ${move-message-macro "hera" "t" "Move/todo"}
          ${move-message-macro "hera" "l" "Move/readlater"}
          ${move-message-folder-hook "hera" "a" "Archiv/unsortiert"}
          ${move-message-folder-hook "heilmann" "a" "Archive"}
          ${move-message-folder-hook "hera" "s" "Junk"}
          ${move-message-folder-hook "heilmann" "s" "Spam"}
          ${move-message-folder-hook "hera" "t" "Move/todo"}
          ${move-message-folder-hook "hera" "l" "Move/readlater"}
          folder-hook . "unmacro index S"
          folder-hook hera/Junk$ "macro index S \":set confirmappend=no\n<tag-pattern>~A\n<save-message>=hera/Junk/Archiv\n:set confirmappend=yes\n<sync-mailbox>\" \"acknowledge all spam: move to hera/Junk/Archiv\""
          macro attach 'V' "<shell-escape>mkdir -p ~/.cache/mutt<enter><pipe-entry>iconv -c --to-code=UTF8 > ~/.cache/mutt/mail.html<enter><shell-escape>firefox ~/.cache/mutt/mail.html<enter>"

          macro index,pager <F6> "<shell-escape>${pkgs.zsh}/bin/zsh -c '${pkgs.sieve-connect}/bin/sieve-connect -s ${
            config.accounts.email.accounts.hera.imap.host or ""
          } -u ${
            config.accounts.email.accounts.hera.userName or ""
          } --passwordfd 3 --edit --remotesieve filter 3<<(cat /run/agenix/mail-password)'\n"
          macro index,pager A "<pipe-message>${pkgs.khard}/bin/khard add-email<return>" "add sender to to khard"

          set query_format="%4c %t %-70.70a %-70.70n %?e?(%e)?"
          set query_command = "${pkgs.notmuch}/bin/notmuch address --output=recipients --deduplicate=address '%s' | grep -i '%s'"
          bind editor <Tab> complete-query
          bind editor ^T complete

          set delete = yes
          set crypt_use_gpgme = yes
          set crypt_replysignencrypted = yes
          set crypt_verify_sig = yes
          set pgp_use_gpg_agent = yes
          set pgp_auto_decode = yes
          set pgp_autosign = no
          set pgp_replysign = yes
          set pgp_replyencrypt = yes
          set pgp_sign_as="${gpg}"
          set pgp_default_key="${gpg}"
          set timeout = 5
          set ts_enabled = yes

          set abort_noattach = ask-no
          set abort_noattach_regex = "(hängt an|anhäng|anhang|anbei|angehängt|attach|attached|attachments?)"
          set abort_unmodified = ask-yes

          alternates ${mutt_alternates}
          set folder="${maildir}"
          mailboxes `find -L ${maildir} -type d -name cur -printf "'%h' "`
          set sendmail="${pkgs.msmtp}/bin/msmtp --read-envelope-from"
          set sort=threads
          set sort_aux=last-date-received
          set realname="${name}"
          set from=malte.ott@maralorn.de
          set use_from=yes
          set fast_reply=yes
          set mailcap_path=${mailcap};
          set include=yes
          set edit_headers=yes
          set mbox_type=Maildir
          set spoolfile="${maildir}/hera/Archiv"
          set record="${maildir}/hera/Archiv/unsortiert"
          set postponed="${maildir}/hera/Drafts"
          set mail_check_stats=yes
          bind index / vfolder-from-query
          set header_cache = "~/.cache/neomutt"
          set date_format="!%y-%m-%d %H:%M"
          set mime_forward=yes
          set mime_forward_rest=yes

          macro index <F5> "!${lib.getExe quick-mail-sync} > /dev/null<enter>"

          source "${hide-sidebar}"
          macro index <right> "<enter-command>source ${hide-sidebar}<enter>"
          macro index <left> "<enter-command>source ${show-sidebar}<enter>"
          set sidebar_folder_indent=no
          set sidebar_short_path=no
          set sidebar_component_depth=2
          set sidebar_width=60
          set sidebar_sort_method="alpha"
          set sidebar_indent_string=" "
          color sidebar_indicator black white
          color sidebar_highlight white blue
          set sidebar_format = "%B%* %?N?%N/?%S"

          set date_format="%F %R"
          set index_format="%Z %D %-15.15L %s"

          ignore *
          unignore from date cc bcc to subject list-unsubscribe

          set query_command = "${pkgs.khard}/bin/khard email --parsable %s"

          # catppuccin latte from https://github.com/catppuccin/neomutt/blob/main/latte-neomuttrc
          color normal		  default default         # Text is "Text"
          color index		    color2 default ~N       # New Messages are Green
          color index		    color1 default ~F       # Flagged messages are Red
          color index		    color13 default ~T      # Tagged Messages are Red
          color index		    color1 default ~D       # Messages to delete are Red
          color attachment	color5 default          # Attachments are Pink
          color signature	  color7 default          # Signatures are Surface 2
          color search		  color4 default          # Highlighted results are Blue

          color indicator		default color7          # currently highlighted message Surface 2=Background Text=Foreground
          color error		    color1 default          # error messages are Red
          color status		  color8 default         # status line "Subtext 0"
          color tree        color8 default         # thread tree arrows Subtext 0
          color tilde       color8 default         # blank line padding Subtext 0

          color hdrdefault  color13 default         # default headers Pink
          color header		  color13 default "^From:"
          color header	 	  color13 default "^Subject:"

          color quoted		  color8 default         # Subtext 0
          color quoted1		  color0 default          # Subtext 1
          color quoted2		  color7 default          # Surface 2
          color quoted3		  color15 default          # Surface 1
          color quoted4		  color15 default
          color quoted5		  color15 default

          color body		color2 default		[\-\.+_a-zA-Z0-9]+@[\-\.a-zA-Z0-9]+               # email addresses Green
          color body	  color2 default		(https?|ftp)://[\-\.,/%~_:?&=\#a-zA-Z0-9]+        # URLs Green
          color body		color4 default		(^|[[:space:]])\\*[^[:space:]]+\\*([[:space:]]|$) # *bold* text Blue
          color body		color4 default		(^|[[:space:]])_[^[:space:]]+_([[:space:]]|$)     # _underlined_ text Blue
          color body		color4 default		(^|[[:space:]])/[^[:space:]]+/([[:space:]]|$)     # /italic/ text Blue

          color sidebar_flagged   color1 default    # Mailboxes with flagged mails are Red
          color sidebar_new       color10 default   # Mailboxes with new mail are Green
        '';
        #alias f__0 ${name} <${mail}>
        #${
        #  builtins.concatStringsSep "\n"
        #  (
        #    lib.imap1 (n: x: "alias f__${toString n} ${name} <${x}>")
        #    alternates
        #  )
        #}
        #send2-hook '~f fill-later' "push <edit-from><kill-line>f__<complete><search>${mail}<enter>"
      };
  };
}
