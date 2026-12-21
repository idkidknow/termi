# 命令行与配置

termi 优先读取 `$XDG_CONFIG_HOME/termi/config.toml`。若 `XDG_CONFIG_HOME` 未设或不是绝对路径，则读取 `~/.config/termi/config.toml`。配置文件可省略。只写需要修改的选项即可，默认值和取值范围见[完整示例](../config.example.toml)。

```toml
[font]
size = 18

[window]
padding_x = 10
padding_y = 8
opacity = 0.95

[keybindings]
toggle_fullscreen = "F9"
```

保存后当前窗口就会更新。可用 `termi --check-config` 检查语法和设置名。配置能指定启动程序和环境变量，请只加载可信文件。

## Home Manager

将本仓库作为 flake 输入 `termi`。如果 Home Manager 模块能通过参数取得 `inputs`，可以这样写出上面的配置。

```nix
{ inputs, ... }:
{
  imports = [ inputs.termi.homeManagerModules.default ];

  programs.termi = {
    enable = true;
    settings = {
      font.size = 18;
      window = {
        padding_x = 10;
        padding_y = 8;
        opacity = 0.95;
      };
      keybindings.toggle_fullscreen = "F9";
    };
  };
}
```

也可以直接把 `inputs.termi.homeManagerModules.default` 放进 `homeManagerConfiguration` 的 `modules` 列表，省去上面的 `imports` 和 `inputs` 参数。

- 启用后会安装此 flake 的 termi、终端描述和 `termi.desktop` 启动项，保留原来的默认终端。可用 `programs.termi.package` 指定其他包，设为 `null` 时只管理配置。
- 省略 `settings` 或设为 `{ }` 时可以继续手写配置。非空时，Home Manager 会生成 `$XDG_CONFIG_HOME/termi/config.toml`。生成的内容会进入 Nix store，请勿在 `settings.env` 中写入密钥。
- 迁移已有配置时，先把原文件移到 Home Manager 配置目录，再用 `settings = builtins.fromTOML (builtins.readFile ./config.toml);` 导入。应用配置后可运行 `termi --check-config` 验证。

## 命令行

| 用法 | 行为 |
| --- | --- |
| `termi` | 启动 `$SHELL`，未设置时使用 `/bin/sh`。默认继承当前目录 |
| `termi -c FILE` 或 `termi --config FILE` | 只读取指定文件。用 `-c /dev/null` 临时使用内置默认值并关闭监听 |
| `termi --check-config` | 检查配置并显示来源，可配合 `-c`。无需 Wayland，不启动子进程 |
| `termi -e PROGRAM ...` 或 `termi -- PROGRAM ...` | 替换配置中的启动程序和参数，沿用工作目录与环境变量。把所有 termi 选项放在前面 |
| `termi --timings` | 将[启动计时](development.md#性能测量)和渲染器写到标准错误 |
| `termi --version` 或 `termi -V` | 显示版本号，无需配置文件或 Wayland 会话 |
| `termi --help` | 显示用法 |

默认配置损坏时，termi 会用内置默认值启动，在窗口中显示文件路径和出错原因。显式指定文件或执行 `--check-config` 时，配置错误会使程序以状态码 1 退出。子进程正常结束时，termi 返回它的退出码。

配置读取、监听、热重载或启动 `xdg-open` 失败时，窗口会显示提示条，同时将完整信息写入标准错误。提示条通常位于底部，挡住光标时会移到顶部。左键单击提示条即可关闭。提示内容不会写入终端历史，也不会改变应用的行列数。

## 保存后生效的范围

每个窗口通过 Linux inotify 监听配置路径，支持直接写入、原子替换和更换符号链接。连续保存会合并处理。直接写入时，termi 等文件关闭后再加载。保存后若有程序立即以只读方式打开文件，更新也可能推迟到该程序关闭文件时。

保存空文件会把可热更新的选项恢复为默认值。文件被删除、读取失败、设置无效或新字体加载失败时，窗口保留上一次有效的设置。修正并保存后，成功重载会自动清除配置错误提示。

| 设置 | 对当前窗口的影响 |
| --- | --- |
| 配色、透明度、光标、响铃、标题、快捷键、鼠标和剪贴板 | 保存后更新。应用临时指定的颜色、光标样式和滚轮模式保留到应用重置 |
| 字体、间距、内边距 | 按需调整行列数并通知应用。网格变化时取消选区。只有修改 `font.size` 才会重置手动缩放 |
| `scrolling.history` | 调小上限会立即丢弃超出的最早记录 |
| `window.app_id`、`window.mode`、`window.columns`、`window.rows`、`keyboard.ime`、`[shell]` 和 `[env]` | 仅新窗口使用这些值 |

## 光标平移

默认关闭。开启后，文本光标沿直线滑到目标位置。连续输入时从当前显示位置转向最新目标。应用查询光标位置和输入法定位仍立即使用目标格。

```toml
[cursor.animation]
enabled = true
duration_ms = 60
```

`duration_ms` 可省略，默认 60 毫秒，范围为 1 到 1000 毫秒。修改时长从下一次移动生效，关闭动画时光标立即到位。

开启后，只要显示位置改变就会平移，包括回车换行、自动折行、滚动和切屏。光标隐藏或闪烁熄灭时保留上次显示的位置，重新出现时从那里移向新位置。

## 链接识别

`mouse.link_prefixes` 指定普通文本中自动识别的 URI 前缀。默认值见[完整示例](../config.example.toml)。下面的设置只自动识别网页、邮件和指定的编辑器链接。

```toml
[mouse]
link_prefixes = ["https://", "http://", "mailto:", "vscode://file/"]
```

列表会替换全部默认前缀，保存后对已显示的文本也生效。每项都要包含协议名和冒号。协议名忽略大小写，冒号之后按原文匹配。例如 `file:/` 可以匹配 `file:/tmp/a` 和 `file:///tmp/a`。

设置 `link_prefixes = []` 只保留应用通过 OSC 8 指定的链接。设置 `open_links = false` 则关闭两种链接的识别、预览和打开操作。

## 自定义快捷键

`[keybindings]` 下的每个值会替换对应动作的全部默认绑定。可以指定一个组合键或字符串数组，用 `[]` 取消绑定。修饰键需完全匹配，可用 Ctrl、Alt、Shift、Super 和 XKB 键名。同一组合键只能绑定一次，桌面合成器可能会先处理某些键。

```toml
[keybindings]
paste = ["Ctrl+Shift+V", "Alt+Insert"]
toggle_fullscreen = []
```
