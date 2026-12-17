# Emacs configuration

A personal Emacs configuration. This glossary holds the words for the features built in this repo that have their own concepts.

## Language

### Pull request review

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

**Review note**:
The reviewer's instruction, written during a review and addressed to an agent, together with the place in the pull request it is about: a hunk, a line range, a whole file, or a passage of the description. A **General note** has no place.
_Avoid_: comment (reserved for Bitbucket comments), feedback

**Description note**:
A **Review note** about a passage of the pull request's description. It carries that passage as a quote, so it needs no file.
_Avoid_: PR comment, description comment

**General note**:
A **Review note** with no place: it is about the pull request as a whole, such as its title.
_Avoid_: empty note, PR note, free note

**Batch**:
The **Review notes** of one review that are sent together, as one message, to the **Target chat**, or copied as Markdown.
_Avoid_: review, feedback, submission

**Sent note**:
A **Review note** whose **Batch** was sent to a **Target chat** or copied as Markdown. It stays with the review, with the number it had in its batch, until **Finish**.
_Avoid_: submitted note, done note, old note

**Reopen**:
To make a **Sent note** unsent again, so that it goes out in the next **Batch**.
_Avoid_: resend, unsend

**Reviewed commit**:
The last commit of the pull request's source branch that a **Review worktree** shows. A refresh moves it to the newest one. For a merged or declined pull request it is the last source commit Bitbucket recorded.
_Avoid_: PR head, review tip, source hash

**Implementing chat**:
The main ECA chat that created the pull request.
_Avoid_: implement agent, implementer

**Implementing worktree**:
The worktree that has the pull request's source branch checked out, where the agent of the **Implementing chat** works. A colleague's pull request has none.
_Avoid_: implementation worktree, agent worktree, source worktree

**Target chat**:
The chat a review sends its batches of **Review notes** to. The reviewer chooses it at the first submit, and can **attach** the review to another chat at any time. It is often the **Implementing chat**, but it can be any other chat, such as a handoff chat.
_Avoid_: feedback chat, review chat

**Attach**:
To make a chat the **Target chat** of a review, in place of the previous one.
_Avoid_: link, bind, retarget
