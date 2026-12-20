# termi

> [!WARNING]
> 纯[溜溜梅](https://en.wikipedia.org/wiki/Large_language_model)制作的[泔水](https://en.wikipedia.org/wiki/AI_slop)，没经过任何[智人](https://en.wikipedia.org/wiki/Human)的 Code Review。这段警告也是[溜溜梅改的](https://github.com/pashippercode/README.MaDe)。
>
> 自用为主，专门增加你不知道有什么用的功能和缺失我不知道有什么用的功能。
>
> [听说](https://cubk.cn/articles/design-philosophy-through-openclaw)现在搞软件开发只需要一个终端和一个溜溜梅，我一看这俩我都有，于是打开终端，照着 [xQc 老师的教程](https://www.youtube.com/watch?v=74PNjnzFzGk)给溜溜梅许了个愿，给我用 Scala 写一个⚡[blazing fast](build.mill#L15)⚡的终端，给我开 128 个 Agent，给我 swarm it，把楼下的池塘给我蒸干，我要看鱼[走路](https://en.wikipedia.org/wiki/Walking_catfish)去隔壁小区，make no mistakes。
>
> 现在我有两个终端了。
>
> 至于我这么喜欢开源的一个人为什么用上了最新最热的非开源许可证 [MITNC](LICENSE)，主要是 [Anthropic](https://www.anthropic.com/news/expanding-safeguards-ai-research) 怕我拿 Claude 训练出一个比 Claude 还聪明的东西，我也怕 Anthropic 拿这份泔水训练出一个比我还蠢的 Claude。

termi 是面向 Linux Wayland 的 GPU 加速终端。每个窗口独立运行一个 Shell 或指定的程序。支持真彩色、中文输入和编程连字，配合 Shell 集成还可以按命令回看输出。

![termi 显示多语言文本、字符样式和真彩色渐变](docs/images/termi.png)

## 构建与运行

需要启用 flakes 的 Nix、Wayland 会话、支持 Wayland 的 EGL 驱动和等宽字体。在仓库根目录运行 `nix run .` 即可启动，也可以先构建再运行。

```sh
nix build
./result/bin/termi
```

默认包 `termi` 包含终端描述。可以用 [Home Manager 安装并声明配置](docs/configuration.md#home-manager)，也可以[将 termi 加入 PATH](docs/usage.md#从命令行启动)。开发与测试见 [Mill 使用说明](docs/development.md)。

## 开始使用

- 用 Ctrl + Shift + C / V 复制和粘贴，按住 Ctrl 单击打开链接。详见[常用操作与 Shell 集成](docs/usage.md)。
- 在 `~/.config/termi/config.toml` 中写入想修改的选项，保存后自动应用。参见[示例配置](config.example.toml)、[命令行与配置](docs/configuration.md)和[字体与列宽](docs/fonts.md)。
- SSH 远端提示 `unknown terminal` 时，请安装 [termi 的终端描述](docs/compatibility.md#ssh)。

[终端协议](docs/compatibility.md) · [开发与测试](docs/development.md) · [MITNC-1.0 许可证](LICENSE)
