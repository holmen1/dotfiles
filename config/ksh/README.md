# Manual ksh profile for root

These files are not installed by any host profile. The accompanying
`.stow-local-ignore` also prevents Stow from linking them accidentally.

To install manually, copy `config/ksh/.profile` to root's `~/.profile` and
`config/ksh/.kshrc` to root's `~/.kshrc`, then make both root-owned.
For a one-off session, run `ENV=/root/.kshrc ksh`, or source the copied file
with `. /root/.kshrc`.

The root profile uses a fixed system PATH, restrictive permissions, and
confirmation prompts for removal, copying, and moving. It does not start X
and does not source files from another user's repository.
