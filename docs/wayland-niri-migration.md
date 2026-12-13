# Wayland / Niri 迁移 TODO 与定期跟进清单

> **目标**：从当前 `Qtile 0.37/X11 + picom + xkeysnail + stalonetray + displayctl` 栈迁移到
> **Niri (Wayland)**，从协议层根治 X11 `override_redirect` tooltip 跨桌面残留与合成器残影，
> 并甩掉 Qtile 私有 API monkey-patch（1000+ 行）和 `xrandr` Reverse PRIME 维护债。
>
> **跟进方式**：定期检查「一、上游跟踪清单」的 Issue/PR 进展；核心阻塞项解决或确认可控后，
> 先在独立 tty2 完成「二、tty2 一票否决实测」，再按「三、仓库内改造清单」分阶段切换。

---

## 一、上游跟踪清单（定期 Check）

- [ ] **Niri 原生 Scratchpad / 隐形工作区**
  - 官方主 Issue：[`niri-wm/niri#845`](https://github.com/niri-wm/niri/issues/845)（Scratch workspaces）
  - 设计主贴：[`niri-wm/niri#329`](https://github.com/niri-wm/niri/discussions/329) / [`#2574`](https://github.com/niri-wm/niri/discussions/2574) / [`#3772`](https://github.com/niri-wm/niri/discussions/3772)
  - 社区 Draft PR：[`niri-wm/niri#2997`](https://github.com/niri-wm/niri/pull/2997)（`workspace "stash" { hidden true; }`）
  - **现状**：官方尚未合入主线；可用「外部 `niri-scratchd` + 末尾普通 `scratch` 组」先跑，若介意末尾组可见则等 `#845` 或跟进 `#2997`。
- [ ] **Niri 触控板手势自定义 / 禁用内置手势**
  - 官方主 Issue：[`niri-wm/niri#372`](https://github.com/niri-wm/niri/issues/372)（Gesture bindings）
  - 社区 PR：[`niri-wm/niri#3771`](https://github.com/niri-wm/niri/pull/3771)（可配置手势）/ [`#3889`](https://github.com/niri-wm/niri/pull/3889)（三指拖拽）
  - 相关讨论：[`niri-wm/niri#4244`](https://github.com/niri-wm/niri/discussions/4244)（禁用内置 swipe）
  - **现状**：主线仍硬编码 3 指滚动/切组、4 指 Overview；若需保留 `scripts/gesture` 的 per-app 手势，等 `#372`/`#3771` 或在 `src/input/` 打极小 patch。
- [ ] **`rofi` Wayland 后端中文输入法（`text-input-v3` / IM 支持）**
  - 本机已安装 `rofi 2.1.2`（已编译 `wayland` + `blocks/calc/emoji` 插件），但 Wayland 后端仍无 `imdkit` 支持。
  - **跟进点**：确认上游 `davatorium/rofi` Wayland IME 支持进展；在此之前，需要中文输入的场景（如 `rofi-hister` 搜中文历史）可临时用 `rofi -x11` 走 `xwayland-satellite`。
- [ ] **Niri / Smithay 虚拟键盘与 `fcitx5` 协同**
  - 关联 PR：[`niri-wm/niri#4548`](https://github.com/niri-wm/niri/pull/4548)（已合入；`wtype` 动态切 keymap 与 `fcitx5` grab 同步的 Smithay 后续修复）
  - **跟进点**：验证仅用 `wtype`/`wlrctl` 发粘贴快捷键（`Shift+Insert` / `Ctrl+V`）在 `fcitx5` 激活态下是否完全稳定；若仍有毛刺则以 `ydotoold` 兜底。
- [ ] **（可选）Niri RemoteDesktop Portal / `libei`**
  - 关联 Issue：[`niri-wm/niri#390`](https://github.com/niri-wm/niri/issues/390) / [`#823`](https://github.com/niri-wm/niri/issues/823)

---

## 二、tty2 一票否决实测清单（不动现有 Qtile）

在独立 tty2 启动最小 Niri 会话，逐项实测通过后再投入全量迁移：

- [ ] **腾讯会议 `wemeetapp` + `ioagui`（`xwayland-satellite`）**
  - 验证入会、音视频、**屏幕共享（`xdg-desktop-portal-gnome` + PipeWire）**、共享顶部悬浮控制条是否正常。
  - 若共享或悬浮条异常，验证 rootful `Xwayland` / `cage` 单独包装兜底是否可接受。
- [ ] **`abush` 后台 Chrome 自动化（非当前 workspace 截图/录帧）**
  - 验证 Chrome 切到后台 workspace 后，`abush` 的 16x16 JPEG screencast producer + 全页 PNG 截图是否会因为 Wayland 停发 `wl_surface.frame` 回调而超时。
  - 若确认被节流：评估在 Niri `window-rule` 中增加极小 patch（`always-send-frame-callbacks true`，仅对主 Chrome 生效，`chatgpt`/`webchat` 保持节流省电）。
- [ ] **Intel 主显 + NVIDIA Turing 外接屏热插拔 & RTD3 省电**
  - 验证接/拔 HDMI/DP 外接屏的动态拓扑切换、混合 DPI 缩放、休眠唤醒无黑屏/幽灵屏。
  - 验证拔掉外接屏后独显能正常回到 `D3cold`（`/sys/bus/pci/devices/.../power/runtime_status` 为 `suspended`）。
- [ ] **`CopyQ` + `inputstr` 粘贴手感**
  - 验证 CopyQ 原生 Wayland 模式下后台监听剪贴板/图片/primary selection 正常。
  - 验证 `global.paste`（先试 `wtype`/`wlrctl`，不行换 `ydotool`）+ `global.currentWindowTitle`（`niri msg --json focused-window`）在 Chrome、kitty、Emacs、`wlfreerdp`、`wemeet`、`fcitx5` 中文激活态下的延迟与可靠性。
- [ ] **`rofi-hister`（`rofi-blocks`）**
  - 实测 `rofi 2.1.2` Wayland 模式下 `rofi-hister` 列表渲染、快捷键与性能，并确认中文输入是否需要 `-x11` 回退。

---

## 三、仓库内迁移改造清单

### 1. Niri 核心配置 & Scratchpad 体系
- [ ] 新增 `~/.config/niri/config.kdl`：
  - 命名工作区：`w, e, d, f, v, n, i, o, c, h, 2`（以及可选的 `scratch`）；
  - 窗口自动归组规则（对应 `.config/qtile/amos_qtile/desktop.py` 中的 `dgroups_app_rules`）；
  - 9 种浮动窗口彩色边框 + 指定窗口无边框（`window-rule { border { ... } }`）；
  - `focus-follows-mouse` 保持关闭；
  - `input.keyboard.xkb` 复用仓库现有 `xkb/symbols/`（部署到 `~/.config/xkb/`）；
  - 利用 Niri 原生 `release { ... }` 绑定替代 `.config/qtile/amos_qtile/bindings.py` 的 `defer_inputstr`；
  - 确认浮动窗鼠标拖拽/缩放修饰键（原 `CapsLock + Button1/Button3` → 适配 Niri `mod-key`）。
- [ ] 实现轻量 `niri-scratchd`（~150 行，监听 `niri msg --json event-stream`）：
  - 直接读取 `.config/qtile/scratchpads.toml`（或迁到 `.config/niri/scratchpads.toml`）；
  - 复刻 7 个 dropdown（`ioa / tdesktop / webchat / chatgpt / bookmarks / stardict / tray`）+ 左右 `shell` 的 toggle、互斥隐藏、`on_focus_lost_hide`、按需拉起。
- [ ] 替换脚本里的 Qtile IPC 调用为 `niri msg`：
  - `scripts/runchat`、`scripts/runai`、`scripts/toggleshell`
  - `scripts/togglewemeet`（用 `niri msg --json windows` 替代 `xcffib` 查 `_NET_WM_PID` + Qtile client）
  - `scripts/gwork.sh`、`scripts/win-handler.sh`
  - `scripts/rofi-hister`（移除 `scripts/rofi-hister-qtile` 预热进程，直接调 `niri msg action focus-workspace f`）

### 2. `abush` 浏览器绑定适配
- [ ] 新增 `niri_binding.py` 适配 `chromium/external-links/host.py` 与 `scripts/ordinary-open-client.py`：
  - 替代 `chromium/external-links/x11_binding.py` + `.config/qtile/amos_qtile/browser.py`；
  - 用 `niri msg --json windows`（`id` / `pid` / `app_id` / `title` / `workspace_id`）校验 `__ABUSH_ORDINARY__:<nonce>` 与进程身份，并用 `focus-window --id` 激活窗口；
  - 补齐对应离线单元测试。

### 3. 键盘映射 & 触控板手势
- [ ] 将 `xkeysnail.py` 迁移为 `xremap` 配置（启用内置 `NiriClient`）：
  - `multipurpose`：`LEFT_CTRL → ESC/LEFT_CTRL`、`RIGHT_SHIFT → ENTER/RIGHT_SHIFT`、`HENKAN → BACKSPACE/HENKAN`；
  - per-app keymap：`Google-chrome/Chromium/chatgpt/webchat`、`TelegramDesktop`、`discord`、`copyq`、`kitty/Emacs` + 全局 `LSuper-F1/F2/F3` 缩放。
- [ ] 触控板手势（`.config/touchegg/touchegg.conf` + `scripts/gesture`）：
  - 待 Niri `#372`/`#3771` 落地或按需打小 patch；如保留 `scripts/gesture`，把 `xdotool`/`xprop` 替换为 `niri msg --json focused-window` + `wtype`/`ydotool`。

### 4. CopyQ & `inputstr`
- [ ] 在 `.config/copyq/copyq-commands.ini` 新增 Niri Wayland 适配脚本：
  - 覆盖 `global.paste`（调用 `wtype`/`wlrctl` 或 `ydotool`）；
  - 覆盖 `global.currentWindowTitle`（调用 `niri msg --json focused-window`）；
  - 验证 `fillText`（`scripts/inputstr`）、`Paste with delay`（含 `FreeRDP` 延迟分支）、`Paste Image with Tag`、`Paste Image as Base64 Data URI` 全部正常。

### 5. 托盘 & 状态指示器 & `c` 组标签栏
- [ ] 替换 `stalonetray` + `scripts/trayorder.py` + 5 个 GTK3 XEmbed 指示器（`scripts/{clock,fcitx5,network,bluetooth,battery}-indicator`）：
  - 保留底层数据采集（D-Bus / sysfs / iwd / BlueZ / upower / fcitx5）；
  - UI 层迁移到 **Quickshell**（可 1:1 复刻 96px 居中弹出托盘 + `c` 组条件顶栏）或 **Waybar**（`SIGUSR1` 切换显隐；`c` 组也可评估直接用 Niri 原生 column tabbed 模式）。

### 6. 周边工具链 & 会话环境
- [ ] 会话启动与环境变量（替代 `.xprofile` + `scripts/startup`）：
  - 设置 `XDG_SESSION_TYPE=wayland`、`XDG_CURRENT_DESKTOP=niri`，同步 `dbus-update-activation-environment --systemd`；
  - 调整 `fcitx5` Wayland 环境变量（保留 `scripts/fcitx5-tmux-hook`，它纯走 OSC 1337，无需改）。
- [ ] 剪贴板 CLI：`xclip` → `wl-copy` / `wl-paste`（`scripts/url`、`scripts/ioa-open`、`scripts/inputclipboard`、`joinwemeet`、`upload` 快捷键）。
- [ ] 截图 / 取色 / OCR / 录屏：
  - `scripts/colorpick` → `niri msg pick-color`
  - `scripts/dshot`、`scripts/ocr` → `grim` + `slurp`
  - `flameshot` → 实测 Wayland 表现，或换 Niri 内置截图 / `satty`
  - `scripts/teiler`、`scripts/recordgif` → `wf-recorder` / `gpu-screen-recorder`
- [ ] 锁屏：`scripts/lockscreen`（`i3lock`）→ `swaylock` / `hyprlock`
- [ ] 护眼色温：`scripts/redshiftctl`（`redshift`）→ `gammastep` / `wlsunset`
- [ ] 显示切换：`scripts/move{home,end,insert}` → `niri msg output <name> on/off`
- [ ] 时间选择弹窗：`scripts/dtinput`（`dtpick-x11`）→ 改调现成 curses 版 `scripts/dtpick`（浮动 kitty）或走 `xwayland-satellite`
- [ ] 远程桌面：`xfreerdp` → `wlfreerdp`（FreeRDP3 原生 Wayland）
- [ ] 更新 `restore.sh` 与 `tests/run-offline.sh` 覆盖新配置

### 7. 切换稳定后可正式退役的组件
- [ ] `.config/qtile/`（含 `patches.py` / `runtime.py` / `scratchpads.py` 及 Qtile 离线单测）
- [ ] `.config/picom.conf`、`picom`
- [ ] `scripts/displayctl`（xrandr/Reverse PRIME 部分）与 `systemd/display-watcher.service`
- [ ] `scripts/tray`、`scripts/trayorder.py`、`systemd/tray.service`
- [ ] `unclutter`（Niri 原生 `cursor { hide-when-typing; hide-after-inactive-ms ...; }`）
- [ ] `feh`、`xset`、`xsetroot`、`xsettingsd`、`ungrab-keyboard`、`xkeysnail.py`、`touchegg`

---

## 四、起因备忘（2026-12-13）

本次评估起因是 **Qtile 0.37/X11 下 Chrome 158 hover tooltip 切桌面后偶发残留**：
- Chrome 的 HTML `title` tooltip（无自动隐藏超时）和不可激活 Tab Hover Card 在 X11 下均为 `override_redirect=true` 顶层窗口；
- Chromium `X11Window::HandleEvent(UnmapNotifyEvent)` 不触发 `OnActivationChanged(false)` / `kMouseExited`，叠加 500ms `will_show_tooltip_timer_` / Renderer IPC 异步竞态、`follow_mouse_focus = False`、Qtile 0.37 自身 `Core.clear_focus()` 不切 X11 focus 以及 `_Window.focus()` 重复写入 `_NET_WM_STATE_FOCUSED`（实测残留 5 个副本），导致 tooltip 偶发钉死在屏幕上。
- 该类问题在 Wayland（`xdg_popup` / subsurface 绑定父窗口）下从协议层彻底消失。
