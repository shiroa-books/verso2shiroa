# verso2shiroa

纯 Lean 4 实现的工具：将基于 **Verso (`VersoManual`)** 编写的 Lean 4 书籍/文档项目转换为 **Shiroa**（Typst）项目。

## 架构设计

1. **完整语义状态导出**：通过目标书籍的 `lake exe <exe> --delay-html-multi <state.json>` 运行 Verso 多轮遍历，得到已展开宏、已抽取 `Highlighted` 代码与编译器输出、已解析交叉引用的 `SavedState`。
2. **类型安全的 Lean 4 转换器**：使用 `Verso.Genre.Manual` 与 `SubVerso.Highlighting` 原生类型解析 `SavedState`，通过可插拔的 `Adapter`（内置 `fp-lean` / `tpil` / `genericStructuralAdapter`）将节点渲染为 Typst，并生成标准 Shiroa 目录结构（`book.typ`、`template/page.typ`、`chapters/*.typ`、`assets/`）。

## 编译

```bash
cd convertor/verso2shiroa
lake build
```

## 使用

```bash
# 一键转换 Verso 书籍目录
convertor/verso2shiroa/.lake/build/bin/verso2shiroa convert \
  upstream/fp-lean/book \
  -o books/fp-lean \
  --repository https://github.com/leanprover/fp-lean

# 或直接从已导出的 Verso SavedState JSON 转换
convertor/verso2shiroa/.lake/build/bin/verso2shiroa from-state \
  books/fp-lean/.verso-state.json \
  -o books/fp-lean \
  --static upstream/fp-lean/book/static \
  --repository https://github.com/leanprover/fp-lean
```
