#+title: autolith-claude

Claude subscription providers for Autolith.

* Meridian

The =meridian= provider sends Anthropic Messages requests to a local
[[https://github.com/rynfar/meridian][Meridian]] proxy, which runs them through the Claude Agent SDK on the
logged-in subscription. It reuses Autolith's Anthropic client and changes
only the transport:

- endpoint =$AUTOLITH_MERIDIAN_URL/v1/messages=, default =http://127.0.0.1:3456=
- =x-meridian-agent: passthrough=, so Autolith executes its own tools
- =x-litellm-session-id= set to the conversation identifier, so each
  conversation resumes one SDK session and its prompt cache
- =MERIDIAN_API_KEY= when proxy authentication is on, else a placeholder
- zero per-token price

Models come from Meridian's =/v1/models= on =(models)=.

** Setup

Add to =~/.config/autolith/init.lisp=:

#+begin_src lisp
(asdf:load-asd #p"~/src/autolith/autolith-claude/autolith-claude.asd")
(asdf:load-system "autolith-claude")
#+end_src

Then select a model:

#+begin_src lisp
(model "meridian/claude-opus-5-5")
#+end_src

=(auth "meridian")= reports Meridian's version, plan and account.

* Claude Code

The =claude-code= provider needs no proxy. Each request runs the logged-in
=claude= CLI with stream-json input and output and speaks the Agent SDK
control protocol over its stdio:

- Autolith's tools are served by an in-process MCP server; the model sees
  them as =mcp__al__NAME= and Autolith sees its own names.
- =--max-turns 1= stops the CLI at the tool boundary. The CLI's placeholder
  tool result is removed from its transcript, and the next request resumes
  with =--resume-session-at= and Autolith's real results.
- The CLI's =stream_event= lines are Anthropic SSE events, relayed through a
  pipe to Autolith's Anthropic stream parser.
- A request extending the previous one resumes the CLI session, so the prompt
  cache stays warm. Any other history starts a fresh session from a
  transcript written from Autolith's history.
- The CLI adds its own context blocks (environment, model, account, date)
  when a transcript has not announced them yet. Those blocks are saved per
  conversation under =~/.cache/autolith-claude/announcements/= and written
  back into rebuilt transcripts at the same position, so a rebuild sends the
  same prompt prefix and reads it from cache.
- Per-request context is appended as final text blocks and ignored when
  comparing histories.
- =(reasoning-effort)= is passed as =--effort=. Models with adaptive thinking
  are asked for summarized thinking, which Claude 4.7 and later omit by default.
- The CLI calls itself =autolith= instead of =sdk-cli=, which subscriptions
  meter about 2x heavier per token. Its memory, CLAUDE.md files, =@file=
  mentions, compaction, tool search, telemetry and feature-flag fetches are
  off (=*claude-code-environment*=).
- The CLI inherits no API keys, tokens or cloud backend settings other than its
  own login (=*claude-code-dropped-prefixes*=, =*claude-code-dropped-suffixes*=),
  so every request runs on the subscription. Another vendor's model id is
  refused before a CLI process starts.
- Child agents and inference frames write the prompt cache for five minutes;
  other conversations keep the CLI's one hour.
- At most =*claude-code-max-processes*= (4) CLI processes run at once; further
  requests wait for a slot. =*claude-code-rate-limit*= holds the latest plan
  window report, and a request refused by a used-up window names its reset time.
- Failures reach Autolith as Anthropic error types: overloaded, rate-limited and
  network failures are retried with backoff. A used-up plan window
  (=plan_limit_reached=) and a refusal to bill extra usage (=billing_error=)
  end the turn (=*claude-code-error-patterns*=).
- When the account starts drawing paid extra usage, =*claude-code-extra-usage*=
  decides: =:notify= (default) warns once per window, =:stop= refuses requests
  until the window resets, =:allow= runs on.

Set =AUTOLITH_CLAUDE_EXECUTABLE= when =claude= is not =~/.local/bin/claude=.
The CLI runs in =~/.cache/autolith-claude/=; its transcripts live under
=~/.claude/projects/-Users-...-cache-autolith-claude/=. Transcripts, system
prompt files and announcement records untouched for
=*claude-code-retention-days*= (3) are deleted in the background, at most
every six hours.

#+begin_src lisp
(model "claude-code/claude-opus-5-5")
#+end_src

=(auth "claude-code")= reports the CLI version.

* Web search

Autolith's =web.run= normally asks the model provider's own search endpoint,
which only the ChatGPT and Grok subscriptions offer. With any other provider,
=src/web.lisp= serves it from self-hosted backends when one is configured:

- =search_query= through SearXNG (=domains= become =site:= terms, =recency=
  becomes a time range),
- =open=, =find= and =click= through Firecrawl's =/v1/scrape=, with each page
  cached per conversation.

Set =SEARXNG_URL=, =FIRECRAWL_API_URL= and, if your Firecrawl needs one,
=FIRECRAWL_API_KEY= in Autolith's environment, or in a =KEY=value= file listed
in =autolith-claude:*web-backend-env-files*=. Both are read at call time, the
environment first. The file list defaults to Hermes Agent's =~/.hermes/.env=,
so an existing Hermes setup is picked up as is. Either backend works on its
own. With neither configured, =web.run= is left to Autolith.

#+begin_src lisp
(setf autolith-claude:*web-backend-env-files*
      (list (merge-pathnames ".config/autolith/web.env" (user-homedir-pathname))))
#+end_src
