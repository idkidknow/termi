# 开发与测试

项目使用 Scala 3、Scala Native、Cats Effect、FS2 和 [wayland4s](https://github.com/idkidknow/wayland4s)。[Nix flake](../flake.nix) 提供 x86_64-linux 和 aarch64-linux 开发环境，依赖版本见 [build.mill](../build.mill) 和 [flake.lock](../flake.lock)。

## 构建

在仓库根目录运行以下命令。首次构建需要联网下载依赖。

```sh
nix develop --command ./mill __.compile
nix develop --command ./mill termi.nativeLink
./out/termi/nativeLink.dest/termi -c config.example.toml --check-config
```

`termi.nativeLink` 同时生成可执行文件及配套的 `terminfo/`。调试时可以用 `-c /dev/null` 排除用户配置的影响。Scala 格式由 [.scalafmt.conf](../.scalafmt.conf) 指定。

升级 termi 版本只需修改仓库根目录的 [VERSION](../VERSION)。Mill 在编译时把版本号写入程序，Nix 的 `termi` 和 `terminfo` 包也读取这个文件。运行 `termi --version` 可查看已安装的版本。

### Nix 打包

`nix build` 和 `nix build .#termi` 构建同一个[原生包](../nix/package.nix)。Nix 根据 [Maven 锁文件](../nix/mtf.lock.json)预取依赖，Mill 在构建沙箱内离线编译和链接。

更新 Mill、Scala Native 或主程序依赖后，用下面的命令重新生成锁文件。升级 Mill 时还要同步 [启动器版本和哈希](../nix/mill.nix)。`termi.bridgeFullClassPath` 用于补齐 Scala Native 链接工具的依赖。

```sh
nix develop .#lock --command mtf archive --fresh --lock nix/mtf.lock.json -- \
  mill --no-daemon termi.prepareOffline + termi.bridgeFullClassPath
nix build
```

## 源码

- [Main.scala](../termi/src/Main.scala) 管理窗口、PTY 和子进程的生命周期。[Loop.scala](../termi/src/Loop.scala) 串行处理事件，EGL 和 GL 调用留在主线程。
- [config](../termi/src/config) 解析命令行和 TOML，监听配置变更。[input](../termi/src/input) 处理键盘、鼠标、输入法和剪贴板。
- [vt](../termi/src/vt) 增量解析 UTF-8 和控制序列，维护主屏、备用屏、回滚记录与终端回报。修改能力声明时请同步检查 [terminfo](../termi/termi.terminfo) 和 XTGETTCAP。
- [graphics](../termi/src/graphics) 负责字体和绘制。启动时的 Pixman 缓冲和后续 OpenGL ES 2.0 渲染共用网格布局。[bindings](../termi/src/bindings) 包含原生库接口。

## 测试

```sh
nix develop --command tests/native
nix develop .#test --command tests/run
```

`tests/native` 运行 [MUnit 测试](../termi/test/src)，无需图形会话。覆盖分块输入、控制序列、重排、Unicode 数据集和 TUI 输出回放。升级 Unicode 时需同步检查 utf8proc、UCD 和 `emoji-test.txt`。

`tests/run` 构建原生程序、虚拟输入设备和 [PTY 测试程序](../tests/pty/src)，运行单元和配置测试，再在独立的无头 Sway 和 Weston 会话中检查交互、协议、像素与退出回收。默认使用软件渲染。将 `TERMI_TEST_DRM` 设为可访问的 DRM 渲染节点路径，可在 Sway 中测试硬件加速。

构建 termi 后可单独运行 `nix develop --command ./mill tests/Config.scala` 验证 CLI 和配置。完整测试构建的程序还可用于单独运行 [Wayland 测试](../tests/wayland/src) 或生成 README 截图。

```sh
nix develop .#test --command ./mill tests.wayland.run
nix develop .#test --command ./mill tests/Screenshot.scala
```

截图写入 `out/termi.png`。测试、截图和图形基准会自动启动并清理各自的无头会话。测试和截图使用 Nix 提供的固定字体与独立缓存，基准使用系统字体。

### VT 差分

```sh
nix develop --command ./mill tests.vtprobe.nativeLink
nix develop .#test --command ./mill tests/Differential.scala --check-common --json out/vt-comparison.json
```

[差分工具](../tests/Differential.scala) 向 termi、libvterm 和 libghostty-vt 发送相同的字节，比较屏幕文本、光标位置和原始回报。`--check-common` 仅要求基础用例一致。协议扩展和终端身份的差异需逐项判断。两个参考库只用于测试。

差分测试和 VT 基准共用[无头探针](../tests/vtprobe/src/Probe.scala)。比较两个版本时，先保留一份旧版的 `out/tests/vtprobe/nativeLink.dest/vtprobe`，再给 `bench/Vt.scala` 传入 `--reference` 和副本路径，交替测量新旧版本。

## 性能测量

```sh
nix develop --command ./mill tests.vtprobe.nativeLink
nix develop --command ./mill bench/Vt.scala -n 5
nix develop --command ./mill bench.nativeLink
nix develop --command ./mill bench/Fonts.scala
nix develop .#test --command ./mill bench/Startup.scala -n 20 --bash
nix develop .#test --command ./mill bench/Live.scala -n 1 --reloads 20 out/termi/nativeLink.dest/termi
```

前两项基准分别测量 VT 吞吐量与峰值内存、字体加载与栅格化。启动基准需要先构建 termi。空闲开销、PTY 往返和配置重载基准还需 `./mill tests.pty.nativeLink` 生成的测试程序。可在脚本名后加 `--help` 查看参数。

`--timings` 的 `presented` 表示首个含 PTY 输出的画面呈现时间。合成器没有提供呈现反馈时，可记录 `content-commit`。`first-commit` 可能为空帧，`first-swap` 只表示首次 GL 交换。

给启动基准加上 `--bash --input` 可在收到呈现反馈后键入第一条命令。`command-result` 从启动进程计时，直到读到命令写入的结果，包含模拟按键的耗时。比较时请固定渲染器、配置、字体和 Shell，记录样本数与分位数。
