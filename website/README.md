# The site of Raise4s

This directory has the documentation site of the library, which is at <https://rcardin.github.io/raise4s/>. It is an [Astro Starlight](https://starlight.astro.build/) project.

The pages are in `src/content/docs/`, with one directory for each part of the documentation: `tutorials`, `how-to`, `explanation` and `reference`. They are the only copy of the documentation text. The landing page is `src/components/Landing.astro`.

## Run and build

You need Node 22.12.0 or later. Run these commands in this directory:

| Command | Effect |
|:---|:---|
| `npm ci` | Installs the dependencies. |
| `npm run dev` | Starts a local server at `http://localhost:4321/raise4s/`, which shows each change immediately. The search and the API pages need a full build. |
| `npm test` | Runs the unit tests of the scripts, the pages and the workflows. |
| `npm run build` | Builds the full site in `dist/`. Run `sbt unidoc` at the root of the repository first, because the build copies the Scaladoc from `target/unidoc`. |
| `npm run build:pages` | Builds the site without a new copy of the Scaladoc. |
| `npm run check` | Checks the built site: the links, the version and the API pages. |
| `npm run preview` | Serves the built site. |

## The version

Write `@VERSION@` in a page where the version of the library belongs. The build replaces it with the latest stable `v*` tag that the current commit can reach. A build in a clone without tags fails. To get the tags, run `git fetch --tags`.

## Deploy

Only a release deploys the site. The workflow `.github/workflows/release.yml` builds it from the release tag after the library is on Maven Central. A push to a branch only builds and checks the site. Thus, a correction to a page is public after the next release.
