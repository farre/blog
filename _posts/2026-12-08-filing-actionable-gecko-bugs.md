---
title: "Filing actionable Gecko bug reports"
date: 2026-12-08
tags: [mozilla, gecko]
---

Most of the times all I need to get started on a Gecko bug is a few lines: open this page, do these things, and compare what happened with what you expected. I can follow along, see the same behavior, and start figuring out why it happens. That's already a good bug report!

The bugs I work on are mostly in DOM and Session History and Navigation. That's where my examples come from, and much of the advice applies across Gecko. If you're using Firefox and want to report a broken site, start with [How do I report a broken site in Firefox desktop?](https://support.mozilla.org/en-US/kb/report-breakage-due-blocking), otherwise [file a report in Bugzilla](https://bugzilla.mozilla.org/enter_bug.cgi).

<!-- more -->

A good report lets someone else reproduce the problem and recognize it when it happens. Some bugs need only a URL and a few clicks; others need several documents, particular server responses, or an automated test. Include enough to reproduce the problem, and as little else as possible.

## Start with steps

Put the steps to reproduce first. Write down what you did, in order, and then what you expected and what actually happened. The environment information goes in Bugzilla's fields as much as possible, which lets the description stay about the bug.

Writing out the steps isn't always the easiest way to explain them, especially if English isn't your first language. Images or a video can help show what you did and what happened. What matters is that someone else can follow along and recognize the problem.

For a concise example of written steps, look at [Bug 2074011](https://bugzilla.mozilla.org/show_bug.cgi?id=2074011#c0). Its reproduction boils down to:

{% frame %}

1. Load `data:text/html,<iframe src="https://example.com">`.
2. In the developer console, switch the evaluation context to the iframe and evaluate `top.close()`.
3. Notice the warning that the attempt to close the window was refused.
4. Evaluate `top.closed`.

**Expected result:** The window is still open, so `top.closed` should be `false`.

**Actual result:** `top.closed` is `true`.
{% endframe %}

That's something I can start investigating right away. The report also links to the relevant source code, which is a nice addition, but it's the URL and steps that demonstrate the problem. At this point the reporter is done. Finding the root cause, and deciding whether it needs a regression test, is up to whoever picks up the bug.

## When an HTML attachment helps

An HTML attachment lets me reproduce the bug even if the live site changes. Keep the test case small and readable, and make sure it matches your written steps. If I need to do anything after opening the file, include those steps in the report.

Use a single HTML file if you can. If the test case needs several files, attach them separately so I can inspect each one.

## When a framework test helps

If your test case needs a server, include the command to start it and the URL to open. Attach any script needed to run it. A small Python script is often enough. If your test case needs a test harness, use [web-platform-tests (WPT)](https://firefox-source-docs.mozilla.org/web-platform/index.html) for web-platform behavior or a [mochitest](https://firefox-source-docs.mozilla.org/testing/mochitest-plain/index.html) when you need Gecko-specific helpers or control over the browser.

Write the smallest test case that shows the bug and run it yourself. Attach the test or a diff, and tell me what command you ran and what happened.

<details markdown="1">
<summary>Framework choice and tests for ongoing coverage</summary>

### Web-platform-tests

For behavior exposed to web content, start with WPT. A test that can run in any browser is especially useful when it captures a difference in how browsers implement the specification. A [JavaScript WPT test](https://web-platform-tests.org/writing-tests/testharness.html) is usually a good fit for DOM API behavior.

The shared tests live under `testing/web-platform/tests/` in the Gecko tree and are synchronized upstream. A test belongs there when it tests web-platform behavior using facilities available to other browsers, even if Firefox is currently the only browser that fails it.

When the data needed by the test isn't available through a web API, a Mozilla-specific WPT under `testing/web-platform/mozilla/tests/` can use facilities such as `SpecialPowers`. These tests use the WPT framework but aren't synchronized upstream. Note that a Firefox-specific preference alone doesn't require a Mozilla-only test, since shared tests can have Firefox-specific configuration.

### Mochitests

Mochitests are useful when you need to inspect the state of the browser. Plain mochitests fit tests of web content that need Gecko-specific helpers. Browser mochitests run in the parent process and fit cases that need direct control over tabs or browser UI. For web-platform behavior that WPT can cover, prefer WPT.

### Python in WPT

Sometimes the missing part of a reproduction is on the server. A navigation bug might depend on a redirect, particular response headers, or the timing of a response. WPT's [server features](https://web-platform-tests.org/writing-tests/server-features.html) cover these cases, and [Python handlers](https://web-platform-tests.org/writing-tests/python-handlers/) are there for when the response needs to depend on the incoming request, state shared between requests, or a particular sequence of events.

WPT's [Python WebDriver tests](https://web-platform-tests.org/writing-tests/wdspec.html), called wdspec tests, can reproduce bugs in WebDriver Classic or WebDriver BiDi and help observe browser internals through those protocols.

### Tests for ongoing coverage

If you're already working on a browser implementation, contributing a test can also be valuable in its own right. It might protect against a regression, cover specification behavior for a new feature, or fill a gap in the existing tests.

Unlike a minimal reproduction, a test contributed for ongoing coverage should check the relevant behavior, including prerequisites whose failure explains why something later doesn't work. Remove assertions about unrelated behavior.

## When a source patch helps

Some bugs, security bugs in particular, only show up when the browser is in a state that web content can't reach on its own. If you need to simulate an adversarial situation like that, do it with a source patch that makes the modification repeatable, rather than with instructions for editing memory in gdb. Explain what the patch changes and what situation it simulates. If you're reporting a security bug in Firefox, follow [Mozilla's instructions for reporting client security bugs](https://www.mozilla.org/en-US/security/client-bug-bounty/).

</details>

## Conclusion

Give whoever picks up the bug a reproduction they can follow and a result they can check. That's what makes a bug report actionable. Everything else, from the root cause to what test coverage the fix needs, can start from there.

Finally, I want to stress that bug reports are invaluable! Without them, Firefox has no chance to improve, or to become more stable and compatible. A filed report is vastly better than an unfiled one. So if you've filed one, or are thinking about it, thank you!

If you have a favorite tip for filing a good bug report, drop it in the comments!

## Postscript

<details markdown="1">
<summary>Here be elephants</summary>

### Why am I actually writing this?

Honestly, it's good to write down best practices so that informal knowledge doesn't get lost. It's also a good way to start a discussion about what could be improved.

And then there are LLMs. Statistical text generation can on occasion be a useful tool, but used without discrimination and discipline it can just as easily produce what amounts to noise, or at least lead to increasing amounts of extra work. Of course any help in making Firefox better is very much appreciated, and this small postscript isn't here to debate the pros and cons of LLMs.

It's here to talk about a particular problem: overly long and prosaic bug reports, coupled with equally long and contrived test cases. If you're a human, you'll very rarely have to think about this. A human who writes a 1000+ word bug report, with a 500+ line test case to boot, is probably on to something big.

What matters here is information density. A long report full of useful observations gives me more to work with but often also more work to do. LLMs make it easy to produce a lot of text without adding observations or evidence, and someone still has to read it all to find out what the report actually establishes. Each paragraph and each part of the test should contribute something that helps me understand or reproduce the problem. The word count itself tells me very little.

But you might be an LLM. Regardless, the same ideas hold. Succinctness, plain language, step by step examples, separation of concerns, and so on. These are all good things whichever way you approach writing a bug report.

We do need to agree on what "succinct" means, though. The example above gives me something I can investigate in 48 words. Claude's idea of "short" leaves room for character development:

> Claude: "Short" is relative. I'm bad at judging my own length, and I'd consider a 600-word report short.

So, just in case, here's a:

### List of don'ts

- Don't replace the steps to reproduce with a narrative of the investigation. Add a few bullets after the reproduction only if they provide useful information beyond what the reproduction already shows.
- Don't leave setup implicit. Say if the bug depends on a changed preference, an extension, or state left over from an earlier run.
- Don't turn a flaky result into a guarantee. If it happens intermittently, say how often you saw it and what you did between attempts, if that mattered.
- Don't bury the steps and results in prose or guesses about the cause. If you have a theory, keep it brief and say what you observed that points to it.
- Don't make the reader extract the reproduction from a custom test runner that launches or drives Firefox, or from a collection of unrelated helper scripts.
- Don't attach files in archives, zip or otherwise. Attach each file on its own.
- Don't obscure a DOM test case with minified JavaScript or Wasm.
- Don't add assertions or subtests that don't help demonstrate the bug.
- Don't require gdb memory edits as part of the reproduction. If you simulate an adversarial situation, prefer a patch that makes the source modification repeatable.
- Don't present a proposed root cause as established fact, or use confidence percentages in place of evidence.
- Don't turn source inspection into a long speculative analysis. Use [Searchfox](https://searchfox.org/) permalinks and explain the connection simply: if condition X has value Y here, then this becomes a problem there.
- Don't bury the reproduction in a long description of a proposed fix. A short paragraph is enough, and a patch is welcome if you have one.
- Don't claim a test passed or failed without running it. State what you ran and what you observed, including whether the run finished.
- Don't submit generated explanations or test code without checking that they describe and reproduce the issue.
- Don't leave readers guessing what they'll see when the bug reproduces.
- Don't leave the purpose of an attachment unclear.
- Finally, don't submit unnecessarily long bug reports!

<div class="pink-elephant" markdown="1" role="img" aria-label="A pink elephant facing forward, with big round ears, a trunk curled to the left, and a little bowler hat.">

```text
                _.._
              .'    '.
            _/________\_
           '------------'
           .-'  ~  ~  '-.
    .----./   \|/  \|/   \.----.
  .'     /    (o)  (o)    \     '.
 /      |      |    |      |      \
(       |   \  |    |  /   |       )
 \      |    '-|    |-'    |      /
  '._   |      |    |      |   _.'
     '--|      |    |      |--'
   .--. |      |    |      |
  (    \|      |    |      |
   \    '------'    |      |
    '.            /        |
      '----------'         |
        |       |  |       |
       (_m__m___)  (__m__m_)
```

</div>

I said that there were elephants.

I realize that there is some irony in writing a long blog post about making bug reports shorter and that "this is way too long for a person to read". But this is prose, so I'm allowed.

</details>

{% include comments.html %}
