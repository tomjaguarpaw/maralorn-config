{ lib, inputs, ... }:
let
  stable-pkgs = inputs.nixos-stable.legacyPackages.x86_64-linux;
  unstable-pkgs = inputs.nixos-unstable.legacyPackages.x86_64-linux;
  inherit (unstable-pkgs.haskell.lib.compose) overrideCabal disableLibraryProfiling dontCheck;
  includePatterns = [
    ".hs"
    ".cabal"
    ".graphql"
    ".typ"
    "LICENSE"
    "CHANGELOG.md"
  ];
  cleanCabalPackage =
    source:
    {
      extraPatterns ? [ ],
      overrides ? _: { },
    }:
    hpkgs:
    let
      cleanSource = lib.sourceFilesBySuffices source (includePatterns ++ extraPatterns);
    in
    lib.pipe { } [
      (hpkgs.callPackage source)
      disableLibraryProfiling
      (overrideCabal (
        old:
        {
          src = cleanSource;
          enableSeparateBinOutput = old.isExecutable or false;
        }
        // overrides old
      ))
      hpkgs.buildFromCabalSdist
    ];
  haskellPackagesOverlay =
    final: prev:
    {
      bluefin = final.callHackageDirect {
        pkg = "bluefin";
        ver = "0.6.0.0";
        sha256 = "sha256-qRi8+HodM7MmpVRGW0ocR98pRywE0392vnWWAcPUobc=";
      } { };
      bluefin-internal = final.callHackageDirect {
        pkg = "bluefin-internal";
        ver = "0.6.0.0";
        sha256 = "sha256-Eon7vMQ7YiuoRqRga7V7mKb/LXZI9HmykTOvISVIkN0=";
      } { };
      github =
        unstable-pkgs.haskell.lib.compose.appendPatch

          (unstable-pkgs.fetchpatch {
            url = "https://github.com/haskell-github/github/commit/2179a701d0372bac687f9dd3fd52a0429082b55d.patch";
            hash = "sha256-yq4Y8hwtLWYXwjfPzJgOyV+mM+v4DdWhNpYWl0A3/AA=";
          })
          prev.github;
      # The test suite pulls in mysql-simple -> pcre-light, broken since nixpkgs dropped pcre1 (NixOS/nixpkgs#578893).
      esqueleto = dontCheck prev.esqueleto;
    }
    // lib.mapAttrs (_: package: package final) myHaskellPackages;
  selectHaskellPackages = attrs: lib.mapAttrs (name: _: attrs.${name}) myHaskellPackages;
  myHaskellPackages = {
    rssfeeds = cleanCabalPackage ./rssfeeds { };
    nixpkgs-bot = cleanCabalPackage ./nixpkgs-bot { };
    bluefin-reflex = cleanCabalPackage ./bluefin-reflex {
      extraPatterns = [ ".js" ];
      overrides = _: {
        # tailwindcss is invoked at compile time by a TemplateHaskell splice
        # (Bluefin.Dialog.ReflexDom.TH.createCss).
        buildTools = builtins.attrValues { inherit (unstable-pkgs) tailwindcss_3; };
      };
    };
    vikunja-tools = cleanCabalPackage ./vikunja-tools {
      overrides = _: { buildDepends = builtins.attrValues { inherit (stable-pkgs) mblaze; }; };
    };
    builders-configurator = cleanCabalPackage ./builders-configurator { };
    habitica = cleanCabalPackage ./habitica { };
    sink-picker = cleanCabalPackage ./sink-picker {
      overrides = _: {
        # The executable resolves these by name at runtime: pactl (pulseaudio),
        # bluetoothctl (bluez), ping (iputils), plus typst — which the
        # bluefin-reflex terminal backend shells out to for rendering prompts —
        # and pandoc, its plain-text fallback when a typst prompt fails to compile.
        enableSeparateBinOutput = false;
        buildTools = builtins.attrValues { inherit (unstable-pkgs) makeWrapper; };
        postInstall = ''
          wrapProgram $out/bin/sink-picker \
            --prefix PATH : ${
              lib.makeBinPath (
                builtins.attrValues {
                  inherit (stable-pkgs)
                    pulseaudio
                    bluez
                    iputils
                    pandoc
                    ;
                  inherit (unstable-pkgs) typst;
                }
              )
            }
        '';
      };
    };
    status-script = cleanCabalPackage ./status-script {
      overrides = _: {
        buildDepends = builtins.attrValues {
          inherit (stable-pkgs)
            gitMinimal
            systemd
            khal
            playerctl
            notmuch
            iputils
            pipewire
            mako
            ;
        };
      };
    };
    abs-import = cleanCabalPackage ./abs-import { };
    inbox = cleanCabalPackage ./inbox {
      overrides = _: {
        enableSeparateBinOutput = false;
        buildTools = builtins.attrValues { inherit (unstable-pkgs) makeWrapper; };
        postInstall =
          let
            simplifyHtml = stable-pkgs.writeText "simplify-html.lua" ''
              function Image(image) return image.caption end
              function Link(link) if link.target == "" or link.target:sub(1, 1) == "#" then return link.content end end
              local function blank(cell) return pandoc.utils.stringify(cell.contents):gsub("\u{a0}", ""):match("^%s*$") ~= nil end
              local function each_row(tbl, f)
                for _, row in ipairs(tbl.head.rows) do f(row) end
                for _, body in ipairs(tbl.bodies) do
                  for _, row in ipairs(body.head) do f(row) end
                  for _, row in ipairs(body.body) do f(row) end
                end
                for _, row in ipairs(tbl.foot.rows) do f(row) end
              end
              local function prune(tbl)
                local spanned, used = false, {}
                each_row(tbl, function(row)
                  for j, cell in ipairs(row.cells) do
                    if cell.col_span ~= 1 or cell.row_span ~= 1 then spanned = true end
                    if not blank(cell) then used[j] = true end
                  end
                end)
                if spanned then return end
                local function clean(list)
                  local out = pandoc.List({})
                  for _, row in ipairs(list) do
                    local cells, full = pandoc.List({}), false
                    for j, cell in ipairs(row.cells) do
                      if not blank(cell) then full = true end
                      if used[j] then cells:insert(cell) end
                    end
                    if full then
                      row.cells = cells
                      out:insert(row)
                    end
                  end
                  return out
                end
                local colspecs = pandoc.List({})
                for j, spec in ipairs(tbl.colspecs) do
                  if used[j] then colspecs:insert(spec) end
                end
                tbl.colspecs = colspecs
                tbl.head.rows = clean(tbl.head.rows)
                for _, body in ipairs(tbl.bodies) do
                  body.head = clean(body.head)
                  body.body = clean(body.body)
                end
                tbl.foot.rows = clean(tbl.foot.rows)
              end
              function Table(tbl)
                prune(tbl)
                if #tbl.colspecs > 1 and not pandoc.write(pandoc.Pandoc({ tbl }), "gfm-raw_html"):find("[TABLE]", 1, true) then return tbl end
                local blocks = pandoc.Blocks({})
                local function add(rows) for _, row in ipairs(rows) do for _, cell in ipairs(row.cells) do blocks:extend(cell.contents) end end end
                add(tbl.head.rows)
                for _, body in ipairs(tbl.bodies) do add(body.head) add(body.body) end
                add(tbl.foot.rows)
                blocks:extend(tbl.caption.long)
                return blocks
              end
            '';
          in
          ''
            wrapProgram $out/bin/inbox \
              --prefix PATH : ${
                lib.makeBinPath (
                  builtins.attrValues {
                    inherit (stable-pkgs)
                      pandoc
                      mblaze
                      xdg-utils
                      fzf
                      ;
                    inherit (unstable-pkgs) typst;
                  }
                )
              } \
              --set INBOX_PANDOC_FILTER ${simplifyHtml} \
              --set MAILFILTER ${stable-pkgs.writeText "inbox-mailfilter" "text/html: pandoc -f html -t gfm-raw_html --wrap=none --lua-filter=${simplifyHtml}\n"}
          '';
      };
    };
  };
  hpkgs = unstable-pkgs.haskellPackages.override { overrides = haskellPackagesOverlay; };
  packages = selectHaskellPackages hpkgs;
in
{
  flake = {
    lib = {
      inherit selectHaskellPackages;
    };
    overlays = {
      inherit haskellPackagesOverlay;
    };
  };
  perSystem.packages = packages // {
    wichteln =
      stable-pkgs.runCommand "wichteln"
        {
          nativeBuildInputs = [ stable-pkgs.lean4 ];
          meta.mainProgram = "wichteln";
        }
        ''
          cp ${./wichteln/Wichteln.lean} Wichteln.lean
          lean -c wichteln.c Wichteln.lean
          mkdir -p $out/bin
          leanc wichteln.c -o $out/bin/wichteln
        '';
  };
}
