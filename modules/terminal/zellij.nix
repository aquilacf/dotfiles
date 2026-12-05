# Zellij: settings, keybinds and plugins, rendered to KDL by Home Manager
{ config, lib, ... }:
let
  # bind "k1" "k2" { Action1; Action2 arg; } — actions are a list to keep their order
  bind = keys: actions: {
    bind = {
      _args = lib.toList keys;
      _children = actions;
    };
  };
  mode = name: binds: { ${name}._children = binds; };
  except = modes: binds: {
    shared_except = {
      _args = modes;
      _children = binds;
    };
  };
  act = name: { ${name} = { }; };
  toMode = m: { SwitchToMode = m; };
  normal = toMode "Normal";
  plugin = name: props: {
    LaunchOrFocusPlugin = {
      _args = [ name ];
    }
    // props;
  };
  floating = name: plugin name { floating = true; };
  sessionPlugin =
    key: name:
    bind key [
      (plugin name {
        floating = true;
        move_to_focused_tab = true;
      })
      normal
    ];
  dirs = [
    "Left"
    "Right"
    "Down"
    "Up"
  ];
  scrollBinds = [
    (bind [ "Ctrl s" ] [ normal ])
    (bind [ "Ctrl c" ] [
      (act "ScrollToBottom")
      normal
    ])
    (bind [ "j" "Down" ] [ (act "ScrollDown") ])
    (bind [ "k" "Up" ] [ (act "ScrollUp") ])
    (bind [ "Ctrl f" "PageDown" "Right" "l" ] [ (act "PageScrollDown") ])
    (bind [ "Ctrl b" "PageUp" "Left" "h" ] [ (act "PageScrollUp") ])
    (bind "d" [ (act "HalfPageScrollDown") ])
    (bind "u" [ (act "HalfPageScrollUp") ])
  ];
in
{
  home-manager.users.${config.system.primaryUser}.programs.zellij = {
    enable = true;
    settings = {
      default_layout = "compact";
      show_startup_tips = false;
      support_kitty_keyboard_protocol = true;
      mouse_mode = true;
      session_serialization = false;

      keybinds._children = [
        {
          normal = {
            _props.clear-defaults = true;
            _children = [
              (bind "Alt Tab" [
                (act "GoToNextTab")
                normal
              ])
              (bind "Alt Shift Tab" [
                (act "GoToPreviousTab")
                normal
              ])
              (bind "Alt Space" [ (toMode "Tmux") ])
            ];
          };
        }
        (mode "locked" [ (bind "Esc" [ normal ]) ])
        {
          tmux = {
            _props.clear-defaults = true;
            _children = [
              (bind "Esc" [ normal ])
              (bind "Tab" [
                (act "GoToNextTab")
                normal
              ])
              (bind "Shift Tab" [
                (act "GoToPreviousTab")
                normal
              ])
            ]
            ++ map (d: bind d [
              { MoveFocus = d; }
              normal
            ]) dirs
            ++ map (d: bind "Shift ${d}" [
              { MovePane = d; }
              normal
            ]) dirs
            ++ map (d: bind "Ctrl ${d}" [ { Resize = "Increase ${d}"; } ]) dirs
            ++ [
              (bind "?" [
                (floating "help")
                normal
              ])
              (bind "v" [
                { NewPane = "Down"; }
                normal
              ])
              (bind "h" [
                { NewPane = "Right"; }
                normal
              ])
              (bind "!" [
                (act "ToggleFloatingPanes")
                normal
              ])
              (bind "[" [ (toMode "Scroll") ])
              (bind "z" [
                (act "ToggleFocusFullscreen")
                normal
              ])
              (bind "b" [
                (plugin "room" {
                  floating = true;
                  ignore_case = true;
                  quick_jump = true;
                })
                normal
              ])
              (bind "t" [
                (act "NewTab")
                normal
              ])
              (bind "," [ (toMode "RenameTab") ])
            ];
          };
        }
        (mode "resize" [
          (bind "Ctrl n" [ normal ])
          (bind [ "h" "Left" ] [ { Resize = "Increase Left"; } ])
          (bind [ "j" "Down" ] [ { Resize = "Increase Down"; } ])
          (bind [ "k" "Up" ] [ { Resize = "Increase Up"; } ])
          (bind [ "l" "Right" ] [ { Resize = "Increase Right"; } ])
          (bind "H" [ { Resize = "Decrease Left"; } ])
          (bind "J" [ { Resize = "Decrease Down"; } ])
          (bind "K" [ { Resize = "Decrease Up"; } ])
          (bind "L" [ { Resize = "Decrease Right"; } ])
          (bind [ "=" "+" ] [ { Resize = "Increase"; } ])
          (bind "-" [ { Resize = "Decrease"; } ])
        ])
        (mode "pane" [
          (bind "Ctrl p" [ normal ])
          (bind [ "h" "Left" ] [ { MoveFocus = "Left"; } ])
          (bind [ "l" "Right" ] [ { MoveFocus = "Right"; } ])
          (bind [ "j" "Down" ] [ { MoveFocus = "Down"; } ])
          (bind [ "k" "Up" ] [ { MoveFocus = "Up"; } ])
          (bind "p" [ (act "SwitchFocus") ])
          (bind "n" [
            (act "NewPane")
            normal
          ])
          (bind "d" [
            { NewPane = "Down"; }
            normal
          ])
          (bind "r" [
            { NewPane = "Right"; }
            normal
          ])
          (bind "s" [
            { NewPane = "stacked"; }
            normal
          ])
          (bind "x" [
            (act "CloseFocus")
            normal
          ])
          (bind "f" [
            (act "ToggleFocusFullscreen")
            normal
          ])
          (bind "z" [
            (act "TogglePaneFrames")
            normal
          ])
          (bind "w" [
            (act "ToggleFloatingPanes")
            normal
          ])
          (bind "e" [
            (act "TogglePaneEmbedOrFloating")
            normal
          ])
          (bind "c" [
            (toMode "RenamePane")
            { PaneNameInput = 0; }
          ])
          (bind "i" [
            (act "TogglePanePinned")
            normal
          ])
        ])
        (mode "move" [
          (bind "Ctrl h" [ normal ])
          (bind [ "n" "Tab" ] [ (act "MovePane") ])
          (bind "p" [ (act "MovePaneBackwards") ])
          (bind [ "h" "Left" ] [ { MovePane = "Left"; } ])
          (bind [ "j" "Down" ] [ { MovePane = "Down"; } ])
          (bind [ "k" "Up" ] [ { MovePane = "Up"; } ])
          (bind [ "l" "Right" ] [ { MovePane = "Right"; } ])
        ])
        (mode "tab" (
          [
            (bind "Ctrl t" [ normal ])
            (bind "r" [
              (toMode "RenameTab")
              { TabNameInput = 0; }
            ])
            (bind [ "h" "Left" "Up" "k" ] [ (act "GoToPreviousTab") ])
            (bind [ "l" "Right" "Down" "j" ] [ (act "GoToNextTab") ])
            (bind "n" [
              (act "NewTab")
              normal
            ])
            (bind "x" [
              (act "CloseTab")
              normal
            ])
            (bind "s" [
              (act "ToggleActiveSyncTab")
              normal
            ])
            (bind "b" [
              (act "BreakPane")
              normal
            ])
            (bind "]" [
              (act "BreakPaneRight")
              normal
            ])
            (bind "[" [
              (act "BreakPaneLeft")
              normal
            ])
          ]
          ++ map (n: bind (toString n) [
            { GoToTab = n; }
            normal
          ]) (lib.range 1 9)
          ++ [ (bind "Tab" [ (act "ToggleTab") ]) ]
        ))
        (mode "scroll" (
          [
            (bind "Ctrl s" [ normal ])
            (bind "e" [
              (act "EditScrollback")
              normal
            ])
            (bind "s" [
              (toMode "EnterSearch")
              { SearchInput = 0; }
            ])
          ]
          ++ lib.drop 1 scrollBinds
        ))
        (mode "search" (
          scrollBinds
          ++ [
            (bind "n" [ { Search = "down"; } ])
            (bind "p" [ { Search = "up"; } ])
            (bind "c" [ { SearchToggleOption = "CaseSensitivity"; } ])
            (bind "w" [ { SearchToggleOption = "Wrap"; } ])
            (bind "o" [ { SearchToggleOption = "WholeWord"; } ])
          ]
        ))
        (mode "entersearch" [
          (bind [ "Ctrl c" "Esc" ] [ (toMode "Scroll") ])
          (bind "Enter" [ (toMode "Search") ])
        ])
        (mode "renametab" [
          (bind "Ctrl c" [ normal ])
          (bind "Esc" [
            (act "UndoRenameTab")
            (toMode "Tab")
          ])
        ])
        (mode "renamepane" [
          (bind "Ctrl c" [ normal ])
          (bind "Esc" [
            (act "UndoRenamePane")
            (toMode "Pane")
          ])
        ])
        (mode "session" [
          (bind "Ctrl o" [ normal ])
          (bind "Ctrl s" [ (toMode "Scroll") ])
          (bind "d" [ (act "Detach") ])
          (sessionPlugin "w" "session-manager")
          (sessionPlugin "c" "configuration")
          (sessionPlugin "p" "plugin-manager")
          (sessionPlugin "a" "zellij:about")
          (sessionPlugin "s" "zellij:share")
        ])
        (except [ "locked" ] [
          (bind "Ctrl g" [ (toMode "Locked") ])
          (bind "Ctrl q" [ (act "Quit") ])
          (bind "Alt f" [ (act "ToggleFloatingPanes") ])
          (bind "Alt n" [ (act "NewPane") ])
          (bind "Alt i" [ { MoveTab = "Left"; } ])
          (bind "Alt o" [ { MoveTab = "Right"; } ])
          (bind [ "Alt h" "Alt Left" ] [ { MoveFocusOrTab = "Left"; } ])
          (bind [ "Alt l" "Alt Right" ] [ { MoveFocusOrTab = "Right"; } ])
          (bind [ "Alt j" "Alt Down" ] [ { MoveFocus = "Down"; } ])
          (bind [ "Alt k" "Alt Up" ] [ { MoveFocus = "Up"; } ])
          (bind [ "Alt =" "Alt +" ] [ { Resize = "Increase"; } ])
          (bind "Alt -" [ { Resize = "Decrease"; } ])
          (bind "Alt [" [ (act "PreviousSwapLayout") ])
          (bind "Alt ]" [ (act "NextSwapLayout") ])
          (bind "Alt p" [ (act "TogglePaneInGroup") ])
          (bind "Alt Shift p" [ (act "ToggleGroupMarking") ])
        ])
        (except [ "normal" "locked" ] [ (bind [ "Enter" "Esc" ] [ normal ]) ])
        (except [ "pane" "locked" ] [ (bind "Ctrl p" [ (toMode "Pane") ]) ])
        (except [ "resize" "locked" ] [ (bind "Ctrl n" [ (toMode "Resize") ]) ])
        (except [ "scroll" "locked" ] [ (bind "Ctrl s" [ (toMode "Scroll") ]) ])
        (except [ "session" "locked" ] [ (bind "Ctrl o" [ (toMode "Session") ]) ])
        (except [ "tab" "locked" ] [ (bind "Ctrl t" [ (toMode "Tab") ]) ])
        (except [ "move" "locked" ] [ (bind "Ctrl h" [ (toMode "Move") ]) ])
        (except [ "tmux" "locked" ] [ (bind "Ctrl b" [ (toMode "Tmux") ]) ])
      ];

      plugins = {
        tab-bar._props.location = "zellij:tab-bar";
        status-bar._props.location = "zellij:status-bar";
        strider._props.location = "zellij:strider";
        compact-bar._props.location = "zellij:compact-bar";
        session-manager._props.location = "zellij:session-manager";
        welcome-screen = {
          _props.location = "zellij:session-manager";
          welcome_screen = false;
        };
        filepicker = {
          _props.location = "zellij:strider";
          cwd = "/";
        };
        configuration._props.location = "zellij:configuration";
        plugin-manager._props.location = "zellij:plugin-manager";
        about._props.location = "zellij:about";
        help._props.location = "https://github.com/karimould/zellij-forgot/releases/latest/download/zellij_forgot.wasm";
        room._props.location = "https://github.com/rvcas/room/releases/latest/download/room.wasm";
      };
    };

    layouts.minimal = ''
      layout {
          pane
      }
    '';
  };
}
