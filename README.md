# Goodreads Scraper

This repository contains a small scraper to export reading data from
Goodreads and turn it into a structured dataset.

I use it as the base for my personal
[Goodreads Wrapped projects in Observable](https://observablehq.com/@irenedelatorre/goodreads-all-books-master-notebook).

The goal of the project is not only to store reading logs, but also to
explore reading habits over time through data visualisation and
narrative summaries.

## What this project does (and doesn’t)

**What it does:**
- Extracts reading history and metadata from Goodreads while logged in
  (dates started/finished, ratings, shelves, pages, reviews).
- Collects additional metadata from individual book pages, such as
  genres and language.
- Stores the data in a flat, analysis-friendly format (CSV) that can be
  reused over time.
- Supports incremental updates, so new books can be added without
  re-scraping everything.

**What it doesn’t do:**
- It is not an official Goodreads API client.
- It does not infer author gender from names or images. The incremental
  workflow can record explicit pronouns or gendered self-descriptions from
  Goodreads author bios in a separate CSV, with the matching text and profile
  URL for review; authors without a matching bio cue remain blank.
- It is not designed as a general-purpose or fully robust scraping
  library.
- It does not guarantee stability if Goodreads changes its markup.

## How I use it

- The scraper collects my Goodreads reading history and metadata
  (dates, ratings, pages, genres, etc.).
- The exported data feeds a master notebook that acts as a long-term
  archive of all my reading logs.
- Each year, I build a separate *Goodreads Wrapped* notebook that
  explores a single year in more depth, both visually and textually.

The
[2025 Wrapped](https://observablehq.com/@irenedelatorre/goodreads-2025-wrapped)
is the most developed version so far, with richer analysis and
storytelling.

## How to run the code

You don’t need to run individual scripts manually.

- The project is organised around **R Markdown files**.
- To generate or update the dataset, you only need to **re-run the
  relevant R Markdown**:
  - one for the **initial scrape** (first-time setup),
  - one for **incremental updates** (new or changed books).
- The R Markdown files take care of sourcing helper functions,
  starting and stopping Selenium, and exporting the output files.

In practice, using the project mostly means re-running an R Markdown
file when you want to refresh your data.

## Technical overview

- The project is written in **R**.
- Scraping is done using **RSelenium** (to handle login-protected pages)
  and **rvest/xml2** for HTML parsing.
- Reading progress is scraped from individual review pages.
- Book metadata (genres, language) is extracted from structured data
  (JSON-LD) when available, with HTML fallbacks.
- The code is organised around two workflows:
  - a **first scrape** to build the initial dataset,
  - an **incremental scrape** to update it with new or changed books.

The code prioritises clarity and inspectability over performance or
abstraction.

## Notes on (my) data

- Goodreads genres are user-generated tags and can be inconsistent.
- Ratings reflect a mix of personal enjoyment and perceived quality.
- Not all books have written reviews; I usually only review books I have
  good things to say about.
- Reading speed and rhythm are often affected by context, such as
  holidays or book clubs.

## Use it yourself

If you're on Goodreads and would like to create a similar summary:

- Feel free to fork this repository and adapt the scraper to your own
  data.
- You will need a Goodreads account and a local Selenium setup.
- Expect to tweak selectors and logic if Goodreads changes its layout.

The code is intentionally simple and meant as a starting point rather
than a polished library.

## A note on development

The code in this repository was developed iteratively with the
assistance of **ChatGPT**, primarily as a thinking partner for debugging,
refactoring, and exploring alternative approaches. Final decisions,
testing, and adjustments were made manually.

If you have questions or want to share what you've built, feel free to
reach out.

Happy reading 📚
