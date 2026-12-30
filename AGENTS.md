# Glaze agent contract

Human-first. Agent-native. Local by design.

Start with `raco glaze inspect --json` and `raco glaze doctor --json`.
Run `raco glaze schema check --json` before merging an API change.

- `main.rkt` owns Racket routes, events, and native-window behavior.
- `glaze.rktd` points schema tooling at the exported route list.
- `glaze-schema.json` is a reviewed release contract; update it explicitly.
- `public/` owns the HTML/CSS/JavaScript interface.
- `public/desktop.css` keeps the toolbar and status bar fixed in the viewport;
  scroll the workspace independently. Preserve keyboard access and system colors.
- `verify.rkt` is the non-interactive native UI acceptance check.
- `dist/` is generated output; rebuild it instead of hand-editing it.
- Glaze is GUI-first. Never replace a failed WebView with a browser fallback.
- Preserve loopback-only serving, Host validation, and token protection.

Use `raco glaze dev` for the real application path, `raco glaze verify` for
title/URL/PNG evidence, and `raco glaze build` for distributable output.

---

## 本产品

- 使用 `D:\ZCode\skills\tlai-product\SKILL.md` 定位当前任务规则；设计/UI 同时读取其 `references/design-standard.md` 与仓内 `design/` 契约。
- 这是什么：跨平台、可扩展的通用文本编辑器，内核用 Racket 写成，WebView 只负责渲染。定位与阶段见 `PRODUCT.md`。
- 本仓不变式：
  - 编辑内核只在 Racket 里；页面不持有编辑逻辑，只渲染内核返回的帧。
  - 按键路径上不做后台工作；后台任务放进 place。
  - 没有三平台延迟证据之前不进入 Core 阶段。
- 当前决策：先验证按键往返延迟，预算 p99 低于 10 ms（见 issue #1）。
- 详细说明：`docs/architecture.md`。

## 发版与更新

- 发版套件（`VERSION`、`info.rkt`、`CHANGELOG.md`、`scripts/`、`tests/update-test.rkt`、`.github/workflows/`）由 `raco glaze init` 生成；`raco glaze doctor --release` 在套件不完整或更新信任根未钉入时拒绝通过。
- `info.rkt`、`VERSION` 与 `CHANGELOG.md` 在同一次提交里一起递增；CI 运行 `raco glaze check-release-version --carrier VERSION`。
- `scripts/update-keys.sh` 把更新公钥钉入 `shared/update.rktd` 与 `shared/update-public.pem`；私钥只存在于仓库 secret `UPDATE_ED25519_PRIVATE_KEY`。
- `v*` 标签发布 draft release；各平台安装、升级与恢复检查通过后再提升为正式版。