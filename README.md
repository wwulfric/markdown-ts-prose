# markdown-ts-prose

在 Emacs 内置的 `markdown-ts-mode` 中直接阅读和编辑 Markdown。排版只改变显示，
原文仍是 Markdown。无需加载个人配置、特定主题或 `markdown-ts-appear`。

## 安装

需要 Emacs 31.1 及以上版本和 `markdown`、`markdown-inline` 两套 Tree-sitter
语法库。包使用了 `markdown-ts-mode` 的部分内部接口，当前在 Emacs 31.1 上测试。

在本目录执行 `make package`，再用 `M-x package-install-file` 选择
`dist/markdown-ts-prose-0.1.0.tar`。也可以直接把包含这两个 Elisp 文件的目录加入
`load-path`，然后调用 `(require 'markdown-ts-prose)`。

打开 Markdown 文件，运行 `M-x markdown-ts-prose-mode` 切换排版。要自动开启并配置快捷键，
可以把下面的代码加到初始化文件中。

```elisp
(defun my-enable-markdown-ts-prose ()
  (when (and (eq major-mode 'markdown-ts-mode)
             (not (buffer-base-buffer))
             (not (string-prefix-p " " (buffer-name)))
             (treesit-parser-list nil 'markdown))
    (markdown-ts-prose-mode 1)))

(add-hook 'markdown-ts-mode-hook #'my-enable-markdown-ts-prose)

(with-eval-after-load 'markdown-ts-mode
  (keymap-set markdown-ts-mode-map "C-c C-x m" #'markdown-ts-prose-mode))
(with-eval-after-load 'markdown-ts-prose
  (keymap-set markdown-ts-prose-mode-map "C-c C-l" #'markdown-ts-prose-edit-link))
```

## 阅读与编辑

- 正文使用变宽字体、额外行距和中英文自动折行。强调和行内代码在光标进入时显示标记。
  在链接上运行 `M-x markdown-ts-prose-edit-link` 可编辑地址。
- 在图形窗口中，正文、表格和代码块共用一列。每个窗口独立居中，窄分屏会收起留白。
  `markdown-ts-prose-width` 默认为 `nil`，随窗口调整。可在开启前设置为固定像素宽度，
  例如 `(setq markdown-ts-prose-width 880)`。边距按字符列取整。
- 规则的管道表格按实际字宽对齐。用上下键逐行浏览，按回车或 Tab 展开源码，
  离开后恢复排版。窗口太窄、表格不规则或在终端中时保留源码。
- 避免在同一缓冲区同时启用其他隐藏 Markdown 标记或接管窗口边距的模式。
  关闭本模式会恢复原来的标记显示、折行和行距设置。

## 测试

`make test` 使用 `emacs -Q` 运行 ERT 测试。可以用 `make test EMACS=/path/to/emacs`
指定 Emacs。两套语法库都需要在该 Emacs 的默认搜索路径中。
