<?php

/* Functions to integrate our pages with external services. */

function _castle_disable_externals()
{
  return (
    CASTLE_ENVIRONMENT == 'offline' ||
    CASTLE_ENVIRONMENT == 'development' ||
    HTML_VALIDATION ||
    CASTLE_GENERATE_OFFLINE);
}

function _castle_disable_stats()
{
  return (
    CASTLE_ENVIRONMENT != 'production' ||
    HTML_VALIDATION ||
    CASTLE_GENERATE_OFFLINE);
}

/* Analytics ------------------------------------------------------------------- */

function echo_piwik_tracking()
{
  if (_castle_disable_stats()) return;

  /* Note: only one piwik.js should be included,
     so don't report to multiple Piwik installations.
     This Piwik code must be synched with
     ../../papers/compositing_shaders_doc/xsl/html_piwik.xsl
     ../../vrml_engine_doc/xsl/html_piwik.xsl
     ../../castle_game_engine/doc/pasdoc/footer.html
  */
  ?>

<!-- Matomo -->
<script>
  var _paq = _paq || [];
  /* tracker methods like "setCustomDimension" should be called before "trackPageView" */
  _paq.push(["setDomains", ["*.castle-engine.sourceforge.net","*.castle-engine.io","*.castle-engine.io","*.castle-engine.sourceforge.io"]]);
  _paq.push(['trackPageView']);
  _paq.push(['enableLinkTracking']);
  (function() {
    var u="//castle-engine.io/piwik/";
    _paq.push(['setTrackerUrl', u+'piwik.php']);
    _paq.push(['setSiteId', '1']);
    var d=document, g=d.createElement('script'), s=d.getElementsByTagName('script')[0];
    g.type='text/javascript'; g.async=true; g.defer=true; g.src=u+'piwik.js'; s.parentNode.insertBefore(g,s);
  })();
</script>
<noscript><p><img src="//castle-engine.io/piwik/piwik.php?idsite=1&rec=1" style="border:0;" alt=""></p></noscript>
<!-- End Matomo Code -->

<?php
  echo_web_vitals_tracking();
}

/* Matomo site that receives the reports of echo_web_vitals_tracking.
   Separate from the main site (1), see below why. */
define('CASTLE_WEB_VITALS_MATOMO_SITE_ID', 3);

/* Report bad layout shifts (CLS) of real visitors to Matomo,
   to find which elements shift on which pages.

   See https://web.dev/articles/debug-performance-in-the-field#cls .

   Plain JS, to be simple: the browser reports each layout shift
   (PerformanceObserver, type "layout-shift", also the ones before this script ran).
   We compute CLS like Google does: shifts within 500 ms of user input don't count,
   the rest are grouped into "session windows" (gaps < 1 s, window < 5 s),
   and CLS is the largest window. This is what Google's web-vitals library does,
   minus its handling of rare cases (back/forward cache restores, prerendering),
   which only matters if we want to match Google's numbers exactly. We don't:
   we want to know which elements move.

   Sends a Matomo event only when CLS is not "good" (> 0.1),
   when the page is being hidden (so usually once per page load):
   - category: "CLS"
   - action: page path
   - name: 4 parts separated by " | ":
     - path of the element that moved in the largest shift,
     - document.readyState when the shift was seen (loading / interactive / complete),
     - time of the shift since the page started loading, rough (0-1s, 1-3s, 3-10s, 10s+),
     - whether the browser translated the page (translated:google, translated:edge,
       translated:lang=xx, or "not translated"); translation changes the text,
       so it moves things after load, which is not our bug
   - value: CLS * 1000 (so 100 = the "good" limit, 250 = the "poor" limit)

   The events go to a separate Matomo site, because Matomo counts an event
   as an action: in the main site it would turn a bounced visit into a
   2-action visit, and change bounce rate and actions per visit.
   That tracker uses no cookies: it doesn't need to recognize returning visitors.

   Temporary: remove when the shifts are found and fixed.
*/
function echo_web_vitals_tracking()
{
  ?>
<script>
(function () {
  if (!window.PerformanceObserver || !PerformanceObserver.supportedEntryTypes ||
      PerformanceObserver.supportedEntryTypes.indexOf('layout-shift') === -1) return;

  var cls = 0, clsShifts = [];            // the largest session window so far
  var windowValue = 0, windowShifts = []; // the current session window
  var reported = 0, tracker = null;

  // Path of the element below body, e.g. "div#content>div.sect1>p".
  function selector(node) {
    var path = [];
    for (; node && node.nodeType === 1 && node.nodeName !== 'BODY'; node = node.parentNode) {
      var classes = typeof node.className === 'string' ? node.className.trim() : '';
      path.unshift(node.nodeName.toLowerCase() + (node.id ? '#' + node.id :
        classes ? '.' + classes.split(/\s+/).join('.') : ''));
      if (node.id) break;
    }
    return path.join('>') || 'body';
  }

  function timeBucket(ms) {
    return ms < 1000 ? '0-1s' : ms < 3000 ? '1-3s' : ms < 10000 ? '3-10s' : '10s+';
  }

  // Whether the browser translated the page.
  // Google Translate (also built into Chrome) adds class "translated-ltr" or
  // "translated-rtl" to <html> and wraps text in <font style="vertical-align: inherit;">,
  // Microsoft Edge adds attributes "_msttexthash" to elements.
  // Other translators may at least change <html lang> (ours is "en" or "en-US").
  function translation() {
    var html = document.documentElement, lang = html.lang || '';
    if (/(^|\s)translated-/.test(html.className) ||
        document.querySelector('font[style*="vertical-align"]')) return 'translated:google';
    if (document.querySelector('[_msttexthash]')) return 'translated:edge';
    if (lang && lang.toLowerCase().indexOf('en') !== 0) return 'translated:lang=' + lang;
    return 'not translated';
  }

  function onShifts(entries) {
    entries.forEach(function (e) {
      if (e.hadRecentInput) return;
      var first = windowShifts[0], last = windowShifts[windowShifts.length - 1];
      if (first && e.startTime - last.time < 1000 && e.startTime - first.time < 5000) {
        windowValue += e.value;
      } else { // start a new session window
        windowValue = e.value;
        windowShifts = [];
      }
      // Describe the element now: later it may be removed from the page.
      var source = (e.sources || []).filter(function (s) { return s.node; })[0];
      windowShifts.push({
        time: e.startTime,
        value: e.value,
        target: source ? selector(source.node) : '?',
        state: document.readyState // loading / interactive / complete; approximate
      });
      if (windowValue > cls) {
        cls = windowValue;
        clsShifts = windowShifts.slice();
      }
    });
  }

  var observer = new PerformanceObserver(function (list) { onShifts(list.getEntries()); });
  observer.observe({type: 'layout-shift', buffered: true});

  function report(event) {
    if (event.type === 'visibilitychange' && document.visibilityState !== 'hidden') return;
    onShifts(observer.takeRecords());
    if (cls <= 0.1 || cls <= reported || !window.Matomo) return;
    reported = cls;
    var largest = clsShifts.reduce(function (a, b) { return b.value > a.value ? b : a; });
    if (!tracker) {
      tracker = window.Matomo.getTracker(
        window.Matomo.getAsyncTracker().getTrackerUrl(),
        <?php echo CASTLE_WEB_VITALS_MATOMO_SITE_ID; ?>);
      tracker.disableCookies();
      // The default in Matomo >= 4; requests sent while the page is being hidden need it.
      tracker.alwaysUseSendBeacon();
    }
    tracker.trackEvent('CLS', location.pathname,
      largest.target + ' | ' + largest.state + ' | ' + timeBucket(largest.time) +
      ' | ' + translation(), Math.round(cls * 1000));
  }
  addEventListener('visibilitychange', report, true);
  addEventListener('pagehide', report, true);
})();
</script>
<?php
}

/* Paypal -------------------------------------------------------------------- */

function paypal_button($with_logos = true)
{
  if (_castle_disable_externals()) return '';

  return ($with_logos ?
    '<form action="https://www.paypal.com/cgi-bin/webscr" method="post">
<input type="hidden" name="cmd" value="_s-xclick">
<input type="hidden" name="encrypted" value="-----BEGIN PKCS7-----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-----END PKCS7-----
">
<input type="image" src="https://www.paypalobjects.com/en_US/i/btn/btn_donateCC_LG.gif" style="border: 0" name="submit" alt="PayPal - The safer, easier way to pay online!">
<img alt="" style="border: 0" src="https://www.paypalobjects.com/pl_PL/i/scr/pixel.gif" width="1" height="1">
</form>
' : '<form action="https://www.paypal.com/cgi-bin/webscr" method="post">
<input type="hidden" name="cmd" value="_s-xclick">
<input type="hidden" name="encrypted" value="-----BEGIN PKCS7-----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-----END PKCS7-----
">
<input type="image" src="https://www.paypalobjects.com/en_US/i/btn/btn_donate_LG.gif" style="border: 0" name="submit" alt="PayPal - The safer, easier way to pay online!">
<img alt="" style="border: 0" src="https://www.paypalobjects.com/pl_PL/i/scr/pixel.gif" width="1" height="1">
</form>' );
}

/* DuckDuckGo ---------------------------------------------------------------- */

/* Our search box, using DuckDuckGo search engine.
  See:
  - Box HTML: https://getbootstrap.com/docs/3.4/components/
  - DuckDuckGo sites:
    https://stackoverflow.com/questions/54701276/how-to-direct-custom-duckduckgo-search-to-specific-site-in-html
  - DuckDuckGo search parameters:
    https://duckduckgo.com/duckduckgo-help-pages/settings/params/
*/
function castle_search_box()
{
  return <<<EOD
<form action="https://duckduckgo.com/" method="get" role="search" class="castle-navbar-search">
  <div class="input-group flex-nowrap">
    <input type="text" class="form-control" name="q" placeholder="Search..." style="min-width: 8em">
    <input type="hidden" name="sites" value="castle-engine.io">
    <input type="hidden" name="kae" value="d">
    <span class="input-group-btn">
      <button type="submit" class="btn">
        <i class="bi bi-search"></i>
      </button>
    </span>
  </div><!-- /input-group -->
</form>
EOD;
}
