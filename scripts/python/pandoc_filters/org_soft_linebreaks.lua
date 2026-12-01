--: Turns hard line breaks into plain newlines in org output.
--:
--: Pandoc's org writer emits hard breaks as `\\` (org forced newlines).
--: `pandoc-convert` used to strip those textually afterwards
--: (`org-trim-forced-newlines` = `sd '\\\\' ''`), which kept the newline
--: but corrupted LaTeX row separators like `0&1\\` inside math. This does
--: the same at the AST level, so math (Math/RawBlock nodes) is untouched.
--:
--: The newline must be raw: a SoftBreak prints as a space under
--: `--wrap=none`, which would merge every line of a chat message
--: (Telegram copies newlines as `<br>`).

function LineBreak()
  return pandoc.RawInline('org', '\n')
end
