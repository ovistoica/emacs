# Emacs configuration

A personal Emacs configuration. This glossary holds the words for the features built in this repo that have their own concepts.

## Language

### Pull request review

**Code host**:
The service that holds a pull request and its comments, such as Bitbucket Cloud or GitHub.
_Avoid_: forge (a Magit package), provider, backend

**Review worktree**:
A second checkout of a repository in which one pull request is reviewed, with the pull request's changes present as unstaged changes.
_Avoid_: review checkout, PR worktree

**Refresh**:
To bring a **Review worktree** up to the newest version of its pull request, keeping the **Reviewed hunks**.
_Avoid_: update, sync, Magit refresh (a redraw of a Magit buffer)

**Restart**:
To put a **Review worktree** on the newest version of its pull request with every change unreviewed again, keeping its **Review notes**. The fallback when a **Refresh** cannot keep the **Reviewed hunks**.
_Avoid_: reset, reopen

**Finish**:
To end a review by removing its **Review worktree**.
_Avoid_: close, done

**Reviewed hunk**:
A hunk that the reviewer staged in a **Review worktree** to mark it as read and accepted.
_Avoid_: approved hunk, staged hunk

**Agent review**:
A review of the user's own pull request, which an agent implemented. Its **Batches** go to a **Target chat**.
_Avoid_: self review, own review

**Peer review**:
A review of a pull request that someone else wrote. Its **Batches** are **posted** to the **Code host** as comments.
_Avoid_: human review, colleague review, external review

**Review note**:
The reviewer's text, written during a review and addressed to whoever acts on it: the agent in an **Agent review**, the pull request's author in a **Peer review**. It comes together with the place in the pull request it is about: a hunk, a line range, a whole file, or a passage of the description. A **General note** has no place.
_Avoid_: comment (reserved for comments on the **Code host**), feedback

**Description note**:
A **Review note** about a passage of the pull request's description. It carries that passage as a quote, so it needs no file.
_Avoid_: PR comment, description comment

**General note**:
A **Review note** with no place: it is about the pull request as a whole, such as its title.
_Avoid_: empty note, PR note, free note

**Batch**:
The **Review notes** of one review that are sent together: as one message to the **Target chat**, copied as Markdown, or **posted** to the **Code host**.
_Avoid_: review, feedback, submission

**Post**:
To send a **Batch** of a **Peer review** to the **Code host**, one comment per **Review note**, each at the place the note is about, either as **Draft comments** or published at once.
_Avoid_: publish (making **Draft comments** visible), upload

**Draft comment**:
A posted comment that only the reviewer sees until it is published on the **Code host**. Bitbucket publishes drafts only from its browser page; GitHub keeps them in the reviewer's pending review and publishes them with the **Verdict**.
_Avoid_: pending comment, unpublished note

**Sent note**:
A **Review note** whose **Batch** was sent to a **Target chat**, copied as Markdown, or **posted**. It stays with the review, with the number it had in its batch, until **Finish**.
_Avoid_: submitted note, done note, old note

**Outdated note**:
An unsent **Review note** whose lines the pull request's newer commits changed or removed. It keeps the place it was written on; when **posted**, it becomes a comment on the whole file that quotes the code it was about.
_Avoid_: stale note, broken note

**Verdict**:
The reviewer's decision on the pull request of a **Peer review**, given on the **Code host**: approve, request changes, or close it unmerged (Bitbucket calls this decline). On a host that can, a comment-only verdict publishes the **Draft comments** with no decision.
_Avoid_: status, approval, review result

**Closed pull request**:
A pull request that ended without being merged. Bitbucket calls it declined and cannot reopen it; GitHub calls it closed and can reopen it. Together with merged pull requests, these are the pull requests a review shows as they last were.
_Avoid_: declined (only Bitbucket's word), rejected, abandoned

**Reopen**:
To make a **Sent note** unsent again, so that it goes out in the next **Batch**.
_Avoid_: resend, unsend

**Reviewed commit**:
The last commit of the pull request's source branch that a **Review worktree** shows. A refresh moves it to the newest one. For a merged or **Closed pull request** it is the last source commit the **Code host** recorded.
_Avoid_: PR head, review tip, source hash

**Implementing chat**:
The main ECA chat that created the pull request.
_Avoid_: implement agent, implementer

**Implementing worktree**:
The worktree that has the pull request's source branch checked out, where the agent of the **Implementing chat** works. A **Peer review** has none.
_Avoid_: implementation worktree, agent worktree, source worktree

**Target chat**:
The chat a review sends its batches of **Review notes** to. The reviewer chooses it at the first submit, and can **attach** the review to another chat at any time. It is often the **Implementing chat**, but it can be any other chat, such as a handoff chat.
_Avoid_: feedback chat, review chat

**Attach**:
To make a chat the **Target chat** of a review, in place of the previous one.
_Avoid_: link, bind, retarget
