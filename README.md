# Emacs PR Review

Review Github / GitLab Pull Request (Merge Request) from Emacs!

> **Note:** GitLab support is experimental. Basic features (viewing, commenting, reviewing, notifications) work, but some features may be missing or incomplete.

![](images/overview.png)


## Prepare

### Install

[![](https://melpa.org/packages/pr-review-badge.svg)](https://melpa.org/#/pr-review)

### Setup token

This project uses [ghub](https://magit.vc/manual/ghub/Creating-and-Storing-a-Token.html#Creating-and-Storing-a-Token),
see its document for more details about how to setup the token.

#### GitHub

Add the following line to `~/.authinfo` (replace `<...>` accordingly):

```
machine api.github.com login <YOUR_USERNAME>^emacs-pr-review password <YOUR_GITHUB_PERSONAL_TOKEN>
```

#### GitLab

Add the following line to `~/.authinfo` (replace `<...>` accordingly):

```
machine gitlab.com/api/v4 login <YOUR_USERNAME>^emacs-pr-review password <YOUR_GITLAB_PERSONAL_TOKEN>
```

#### Configure forges (`pr-review-forges-alist`)

Multiple GitHub / GitLab instances (including enterprise / self-hosted) are
configured through a single variable `pr-review-forges-alist`.
Each entry maps a **host name** to `(FORGE-TYPE API-HOST USERNAME)`:

```elisp
(setq pr-review-forges-alist
      '(("github.com"                . (github nil nil))          ;; default, reads api-host & username from ghub config
        ("gitlab.com"                . (gitlab nil nil))          ;; same for gitlab
        ("github.corp.my-company.com" . (github "github.corp.my-company.com/api/v3" "my-username"))
        ("gitlab.internal.dev"        . (gitlab "gitlab.internal.dev/api/v4" "my-username"))))
```

- `FORGE-TYPE`: `github` or `gitlab`.
- `API-HOST`: API host domain string, or `nil` to read from ghub config.
- `USERNAME`: username string, or `nil` to read from ghub config.

The first entry is used as the default forge (e.g. for `pr-review-notification`).

> **Migration note:** `pr-review-ghub-username` and `pr-review-ghub-host` are
> now obsolete. They still work as fallbacks, but you should migrate to
> `pr-review-forges-alist`.

<details>
  <summary>Legacy setup (deprecated)</summary>

You may customize username and api host (for github enterprise instances) using [ghub](https://magit.vc/manual/ghub/Github-Configuration-Variables.html#Github-Configuration-Variables),
or you can also set `pr-review-ghub-username` and `pr-review-ghub-host` for pr-review only.

For github enterprise, just for reference:

  1. set pr-review-ghub-host to "github.corp.my-company.com/api/v3"
  2. set pr-review-ghub-username
  3. in ~/.authinfo, use `machine github.corp.my-company.com/api/v3 login my-username^emacs-pr-review password ghp_xxxxxxxxxxxx`

</details>

## Usage

This package provides the following entrypoint:

- `M-x pr-review`: open a PR / MR with given URL (supports both GitHub and GitLab URLs).
- `M-x pr-review-notification`: list notifications (GitHub notifications or GitLab To-Do items) in a buffer, and open PRs/MRs from it
- `M-x pr-review-search-open`: search in github and select a PR from search result.
- `M-x pr-review-search`: like above, but list results in a buffer
- `M-x pr-review-goto-line-in-diff`: from a line of a file in a checkout of the PR, go to the same place in the diff of the PR, which must already be open.  On a line with git-gutter's deletion sign, go to the deleted lines.
- `M-x pr-review-goto-line-in-file`: the reverse; from a line of the diff, go to the same place in the file itself, in the checkout at `pr-review-checkout-directory`.

These commands, `C-c C-f`, and jumps between review threads and the diff save the old position in the xref history: use `M-,` (`xref-go-back`) to return to it.  Jumps that move another window showing the same PR do not.

Suggested config (especially for evil users):

```elisp
(evil-ex-define-cmd "prr" #'pr-review)
(evil-ex-define-cmd "prs" #'pr-review-search)
(evil-ex-define-cmd "prn" #'pr-review-notification)
(add-to-list 'browse-url-default-handlers
             '(pr-review-url-parse . pr-review-open-url))
```

Personally I suggest two possible workflows:

1. Use `pr-review-notification` as your "dashboard" and enter PR review from it.
2. Use [notmuch](https://notmuchmail.org/notmuch-emacs/) (or some other email client in emacs) to
receive and read all github notification emails and start `pr-review` from the notmuch message buffer.
Running `pr-review` in the email buffer will automatically find the PR url in the email.


### Keybindings in PrReview buffer

There's three most-used keybindings:

- `C-c C-c`: add a comment based on current context.
  - When current point is on a review thread, add a comment to current thread;
  - When current point in on the changed files, add a pending review thread to current changed line; you can also add it to multiple lines by selecting a region;
  - Otherwise, add a comment to the pull request.
- `C-c C-s`: perform some "action" based on current context.
  - When current point is on a review thread, resolve current thread;
  - When current point is on the changed files, or there are any pending reviews, prompt to submit the review with action;
  - Otherwise, prompt to merge, close or re-open the PR.
- `C-c C-e`: edit the content under point based on current context, the following items can be updated (if you have the right permission):
  - PR description
  - PR title
  - Comment
  - Comment in a review thread
  - Pending review thread

There's also buttons (clickable texts) for major actions (e.g. reply, submit review), you can just use them.

Some other keybindings or commands:

- `C-c C-r`: refresh (reload) current buffer; if only some commits are selected, go back to viewing all of them
- `C-c C-v`: view current changed file under point (either HEAD or BASE version, based on current point) in a separated buffer; in the original diff shown in a review thread, view the version that the thread was made on
- `C-c C-o`: open this pull request in external browser
- `C-c C-q`: request reviewers
- `C-c C-l`: set labels
- `C-c C-j`: set reactions (emojis) for comment or description under current point
- `C-c C-f`: view current file; invoke with `C-u` prefix to select head or base
- `C-c C-d`: open current diff; invoke with `C-u` prefix to select file
- `RET` on a line in the list of commits: view only that commit, or it and all later ones (GitHub only); in the second case, review threads are still shown in the diff, with a count of those in files not shown
- `M-x pr-review-select-commit`: select only some commits for review, e.g., just one
  You can comment on the selected commits; lines that GitHub would not accept are refused right away.  Submit pending comments before switching to or from a single earlier commit

Evil users will also find some familiar keybindings. See `describe-mode` for more details.

### Customization

- `pr-review-forges-alist`: configure multiple GitHub / GitLab instances (see [Configure forges](#configure-forges-pr-review-forges-alist) above).
- `pr-review-default-hide-commenter`: a list of author login names whose review comments are collapsed (hidden) by default. Useful for hiding noisy bot comments (e.g. `'("codecov-bot" "dependabot")`). Default is `nil` (show all).
- `pr-review-thread-context-lines`: number of lines shown before and after a review thread in the diff, when it is about a line that the PR (or the selected commits) does not change.  Default is 4.

### Keybindings in PrReviewInput buffer

When you are adding or editing the comment, you will be editing in a new PrReviewInput buffer.
Keybindings in this buffer:

- `C-c C-c`: Finish editing, confirm the content
- `C-c C-k`: Abort, drop the content
- `C-c @`: Mention some other (inserting `@username`)

Recommend using (company-emoji)[https://github.com/dunn/company-emoji] to insert emojis in PrReviewInput buffer.

### Keybindings in PrReviewNotification buffer

- `RET`: Open the PR/MR (While this buffer lists all types of notifications, only Pull Requests / Merge Requests can be opened by this package)
- `C-c C-n` / `C-c C-p` (`gj` / `gk` for evil users): next/prev page
- Refresh with `revert-buffer` (`gr` for evil users)
- `C-c C-t`: toggle filters

Actions in this buffer works like `dired`: items are first marked, then executed:

- `C-c C-r` (`r` for evil users): mark as read. Note that items are automatically marked as read when opened.
- `C-c C-d` (`d` for evil users): mark as unsubscribe (delete).
- `C-c C-s` (`x` for evil users): execute marks
- `C-c C-u` (`u` for evil users): unmark item
