# Burin

[English](README.md) · [中文](README.zh-CN.md)

跨平台、可扩展的文本编辑器，内核用 Racket 写成。Burin 学习 Emacs 和 Vim
的精髓，但不背它们的历史包袱：编辑内核在 Racket 里，三平台逻辑完全相同；页面只渲染 Racket 返回的内容；扩展用 Racket 编写。

**当前阶段：技术验证（spike）。** 第一个问题是按键能否足够快地往返
WebView → Racket → WebView，让打字感觉不到延迟。仓库目前只包含这项测量。

## 安装

Burin 处于技术验证阶段，尚未发布安装包。用 `raco glaze build --entry main.rkt --out dist` 从源码构建，生成的 `dist/` 可在 macOS（Apple Silicon）、Windows x64 与 Linux x64 上运行。正式版本会附带各平台安装包、`SHA256SUMS` 以及用仓内 `shared/update-public.pem` 所钉公钥验签的 Ed25519 签名 `update-manifest.json`。

## 运行延迟基准

需要 Racket 9.0 以上、[Glaze](https://github.com/turlamai-labs/glaze) 包
（`raco pkg install --auto glaze`），以及 Glaze 要求的平台 WebView 运行时。

```sh
racket main.rkt                        # 打开窗口，手动输入
BURIN_BENCH_AUTO=1 racket main.rkt     # 脚本化基准，输出 p50/p95/p99
BURIN_TRANSPORT=http racket main.rkt   # 同一页面走 HTTP 适配器
```

设置 `BURIN_BENCH_OUT=<文件>` 可同时把结果写成 JSON。

## 目前的结果

Windows x64、Racket 9.3、Glaze 0.20、WebView2，连续采样 200 次：

| 路径 | p50 | p95 | p99 |
| --- | --- | --- | --- |
| 原生桥，请求到响应 | 20.8 ms | 22.0 ms | 26.3 ms |
| HTTP 适配器，请求到响应 | 约 4.5 ms | – | – |
| 本地更新，不经桥 | 0.0 ms | 0.1 ms | 0.1 ms |

原生桥比 HTTP 适配器慢，原因是 Windows 宿主的消息循环每轮固定休眠
10 毫秒，一次请求要经过它两次。目标是 p99 低于 10 毫秒，所以宿主循环
必须改成事件驱动，架构才算确认。macOS 和 Linux 尚未测量。

## 许可证

MIT
