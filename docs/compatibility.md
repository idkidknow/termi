# 终端兼容性

termi 面向 UTF-8 应用，默认设置 `TERM=termi`、`COLORTERM=truecolor` 和 `TERM_PROGRAM=termi`，并通过 `TERM_PROGRAM_VERSION` 传递版本号。字素和双宽字符的处理见[字体与列宽](fonts.md)。

终端回报使用 7 位 ESC 序列。应用可发送 XTVERSION 查询（`CSI > q`），回报为 `DCS > | termi 版本号 ST`，其中名称和版本号之间有一个空格。

## terminfo

构建会把[终端描述](../termi/termi.terminfo)编译到可执行文件旁的 `terminfo/`。termi 将它加入子进程的 `TERMINFO_DIRS`，保留原有搜索路径。若在 `[env]` 指定了其他 `TERM` 或自定义 `TERMINFO_DIRS`，需自行提供对应条目。

在 termi 里运行 `infocmp -x termi` 检查条目，`tput colors` 应返回 `256`。可用 `tic -x -o "$HOME/.terminfo" termi/termi.terminfo` 安装到用户目录，或用 `nix build .#terminfo` 单独构建 `result/share/terminfo`。

## SSH

SSH 分配 PTY 时会传递 `TERM`。若远端报告 `unknown terminal`，请在本地仓库根目录执行下面的命令，把 `host` 换成目标主机。远端需要 ncurses 的 `tic`。

```sh
ssh host 'tic -x -o "$HOME/.terminfo" -' < termi/termi.terminfo
```

无法安装时，可用 `TERM=xterm-256color ssh host` 临时连接。

## 远程复制

OSC 52 **只支持写入，读取请求没有应答**。默认允许有键盘焦点的窗口写入普通 Wayland 剪贴板，SSH 远端输出也可能覆盖本机剪贴板。若要禁止写入，在配置中加入以下内容。

```toml
[clipboard]
osc52_write = false
```

写入目标应留空或包含 `c`，单独指定主选区 `p` 会被忽略。解码后最多 1 MiB，内容须为非空且不含 NUL 的 UTF-8 文本。禁用写入后，XTGETTCAP 会报告 `Ms` 不可用，静态 terminfo 条目保持不变。手动复制与粘贴不受影响。

## 命令与工作目录

- OSC 133 的 `A`、`B`、`C`、`D` 依次标记提示符、输入、输出和命令结束。`D` 可附带 0 到 255 的十进制退出码。缺少 `D` 时，下一个主提示符结束上一段输出，退出码未知。另支持 `L`、`N`、`P` 和 `I`，续行和右侧提示符不增加跳转位置。
- OSC 7 接受 `file://主机名/绝对路径`，可省略主机名。路径中的百分号编码按 UTF-8 解码一次，保留字面加号。`kitty-shell-cwd://` 的路径按原文处理。报告只用于记录目录，复制时仅取路径。
- 每个物理行最多保留 64 个命令标记，单条目录报告最多 8192 字节。终端复位会清除标记和目录。操作方式见 [Shell 集成](usage.md#shell-集成)。

## 颜色与样式

`setaf` 和 `setab` 使用 256 色索引。支持真彩色、粗体、斜体、删除线、反显，以及单线、双线、波浪线、点线、虚线五种下划线和独立线色。

| 用途 | 设置或查询 | 恢复配置 |
| --- | --- | --- |
| 调色板 | `OSC 4`，索引 0 到 255 | `OSC 104`，可列出多个索引，省略时重置全部 |
| 前景、背景、光标 | `OSC 10`、`11`、`12` | `OSC 110`、`111`、`112` |
| 深浅模式 | `CSI ? 996 n` 查询，`CSI ? 2031 h` 订阅配色变化 | `CSI ? 2031 l` 取消订阅 |

用 `?` 代替 OSC 颜色值即可查询，例如 `OSC 10 ; ? ; ? ST` 查询前景和背景。回报沿用查询的结束符 BEL 或 ST。支持十六进制、`rgb:`、`rgbi:` 和 X.Org 色名。配置文件中的颜色统一写成 `"#RRGGBB"`。

修改配置后，应用临时覆盖的颜色保留到重置。使用默认色和索引色的现有文字及回滚内容会随配色更新，直接指定的 RGB 值保持不变。深浅模式取决于配置中的默认背景色。订阅后需单独查询初始值，配色变化时收到 `CSI ? 997 ; 1 n`（深色）或 `CSI ? 997 ; 2 n`（浅色）。

## 输入与显示

| 功能 | 行为 |
| --- | --- |
| 键盘 | 默认使用传统编码。应用可启用 [Kitty 键盘协议](https://sw.kovidgoyal.net/kitty/keyboard-protocol/)，主屏和备用屏分别保存状态。终端快捷键优先 |
| 鼠标 | 跟踪模式下用 `CSI ? 1006 h` 报告字符坐标，`CSI ? 1016 h` 报告物理像素坐标，文字区域左上角为 `1,1`。模式 1007 控制备用屏滚轮转方向键 |
| 指针 | 合成器提供 `cursor-shape-v1` 时支持 OSC 22 设置、查询和保存指针形状，每个屏幕最多 16 层 |
| 输入法与缩放 | 支持 Compose。中文预编辑需要 `text-input-v3`，分数缩放需要 `fractional-scale-v1` 和 `viewporter` |
| 尺寸 | `CSI 14 t`、`16 t`、`18 t` 分别查询文字区域像素、单元格像素和行列数。模式 2048 在订阅时和尺寸变化时报告，保留 `SIGWINCH` |
| 同步输出 | 模式 2026 在更新期间保留上一帧，按键和查询继续响应。结束、复位、网格尺寸改变或等待一秒后显示最新内容 |

XTGETTCAP 可查询终端名、颜色、调色板、下划线、同步输出和剪贴板能力。一次查询多个名称时逐项回复，字符串保留 terminfo 参数。详细的按键和控制序列见 [termi.terminfo](../termi/termi.terminfo)。
