// ==UserScript==
// @name    ao3 download buttons
// @description Adds download buttons to each work blurb on AO3's works index pages.
// @namespace   ao3
// @include     http*://archiveofourown.org/*works*
// @include     http*://archiveofourown.org/*bookmarks*
// @include     http*://archiveofourown.org/*readings*
// @include     http*://archiveofourown.org/series/*
// @grant       none
// @version     2026-11-16
// @updateURL    https://github.com/irrationalpie7/fandom-scripts/raw/main/tampermonkey/ao3-convenient-download.pub.user.js
// @downloadURL  https://github.com/irrationalpie7/fandom-scripts/raw/main/tampermonkey/ao3-convenient-download.pub.user.js
// ==/UserScript==

(function () {
  const blurbs = Array.from(document.querySelectorAll('li.blurb'));

  if (!blurbs.length) {
    return;
  }

  const style = document.createElement('style');
  style.innerHTML = `.blurb .download.actions > a {
    padding-block: 0;
    padding-inline: .5em;
    margin-block-start: .2em;
  }

  .blurb .download.actions {
    display: inline-block;
  }`;
  document.head.appendChild(style);

  blurbs.forEach(blurb => {
    let workId;
    let title;

    try {
      const titleLink = blurb.querySelector('.header.module .heading a');

      title = titleLink.textContent.trim();
      workId = (titleLink.href.match(/\/works\/(\d+)\b/) || [])[1];
    } catch (ex) {
    }

    if (!workId) {
      console.log('[ao3 download buttons] - skipping non-downloadable blurb:', blurb);
      return;
    }

    const format = 'html';
    const downloadHref =
        `/downloads/${workId}/${encodeURIComponent(title)}.${format}?updated_at=${Date.now()}`
    const div = document.createElement('div');
    blurb.querySelector('h4.heading')?.appendChild(div);
    div.innerHTML = `<a href="${downloadHref}" download aria-label="download">⬇️</a>`;
    div.className = 'download actions';
  });
})();
