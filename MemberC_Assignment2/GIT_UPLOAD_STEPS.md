# Upload Member C's R contribution to GitHub

1. Extract the ZIP. Open the group's existing private GitHub repository.
2. Create a branch named member-c-assignment2 from the team's default branch.
3. Copy the extracted MemberC_Assignment2 folder into the agreed path, for example assignment2/member_c/.
4. In GitHub, choose Add file > Upload files; upload the R scripts, README, split manifest (if authorized), verified split summary, empty teammate template and instructions. Preserve the directory structure. Do not upload the raw dataset or unapproved record-level files.
5. Commit: Add Member C Assignment 2 shared split and Random Forest R scripts.
6. Create a pull request into the default branch.

## Command-line alternative (Git Bash)
```bash
git clone <GROUP_REPOSITORY_URL>
cd <REPOSITORY_FOLDER>
git switch -c member-c-assignment2
```
Copy the extracted contents into assignment2/member_c/ in your clone, then:
```bash
git add assignment2/member_c/
git status
git diff --cached --stat
git commit -m "Add Member C Assignment 2 shared split and Random Forest R scripts"
git push -u origin member-c-assignment2
```
After executing R successfully, add approved R evaluation outputs in a new commit. Do not upload other members' model implementations; their prediction files should be integrated only after they are supplied and authorized. Do not force-push or overwrite teammates' changes. Keep original dataset and local model binaries out of the public repository.
