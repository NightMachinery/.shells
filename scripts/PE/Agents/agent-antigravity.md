# Reading Skills Under agy

The skills agy lists under `~/.gemini/config/skills/` (or the Paseo driver's
`~/.agy-driver/gemini/config/skills/`) are links into the repositories that
hold them. agy refuses to read a file through a link in its own config folder,
with "Matches hardcoded system protection boundary rule", and the refusal
names the path the link resolves to. Read the skill there with `read_file`:
it is the same file, reading it is allowed, and it bypasses nothing. Read the
skill's other files (`references/`, `scripts/`) from that folder too.
