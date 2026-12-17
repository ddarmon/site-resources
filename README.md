# David Darmon’s site resources

[resources.thirdorderscientist.org](https://resources.thirdorderscientist.org/) hosts teaching materials, notebooks, figures, and downloads linked from [Third Order Scientist](https://thirdorderscientist.org/) and [Practically Insignificant](https://ddarmon.github.io/).

| Directory | Contents |
| --- | --- |
| `teaching/` | Course pages, lesson plans, and datasets |
| `notebooks/` | [Research notebooks](https://resources.thirdorderscientist.org/notebooks/) |
| `images/` | Figures embedded in articles |
| `files/` | PDFs and other downloads, including my [CV](https://resources.thirdorderscientist.org/files/cv.pdf) |

## Publishing

GitHub Pages builds the repository root on `main`. Keep the custom hostname in `CNAME`. A file at `files/cv.pdf` is served at `https://resources.thirdorderscientist.org/files/cv.pdf`. Use relative links within the site and the full HTTPS address in other sites and feeds.

Before pushing, review the staged changes for private material and check that links resolve with the exact capitalization of the tracked filenames. Preserve published paths when replacing files. After pushing, check the Pages deployment in GitHub Actions and open the affected URLs. When editing generated material, update its source too so future builds preserve the links.
