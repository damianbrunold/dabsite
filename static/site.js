// (Theme bootstrap moved to /static/theme.js so it can run before
//  first paint; this file is `defer`red.)

// Confirm-before-submit: any <form> carrying data-confirm="<msg>" pops
// a confirmation dialog before submitting. Replaces inline
// onsubmit="return confirm(...)" handlers, which are blocked by our
// strict CSP (script-src 'self', no unsafe-inline).
(function () {
    document.addEventListener('submit', function (ev) {
        var form = ev.target;
        if (!form || form.tagName !== 'FORM') return;
        var msg = form.getAttribute('data-confirm');
        if (!msg) return;
        if (!window.confirm(msg)) ev.preventDefault();
    }, true);
})();

// "Back" links (a[data-history-back], e.g. on error pages) go back in
// the history when there is one, so a form keeps what was typed; their
// href is the fallback.
(function () {
    document.addEventListener('click', function (ev) {
        var a = ev.target.closest && ev.target.closest('a[data-history-back]');
        if (!a || history.length < 2) return;
        ev.preventDefault();
        history.back();
    });
})();

// Live pages (<main data-live>): their POST forms are sent in the
// background; the response (the page the action redirects to) replaces
// <main>, so ticking off a grocery item neither reloads nor jumps. A
// redirect to another page is followed normally; any failure falls back
// to a plain submit. Other scripts re-bind the new <main> through
// window.dabsite.onSwap(fn).
window.dabsite = (function () {
    var hooks = [];
    function onSwap(fn) { hooks.push(fn); }
    document.addEventListener('submit', function (ev) {
        var form = ev.target;
        if (ev.defaultPrevented || !form || form.tagName !== 'FORM') return;
        if ((form.getAttribute('method') || '').toLowerCase() !== 'post') return;
        var main = document.querySelector('main[data-live]');
        if (!main || !main.contains(form)) return;
        ev.preventDefault();
        var focused = document.activeElement;
        var focusName = focused && focused.form === form && focused.name &&
            focused.tagName !== 'BUTTON' ? focused.name : null;
        var focusForm = form.getAttribute('action');
        form.classList.add('busy');
        fetch(form.action, {
            method: 'POST',
            credentials: 'same-origin',
            body: new URLSearchParams(new FormData(form))
        }).then(function (r) {
            var u = new URL(r.url, location.href);
            if (!r.ok || u.pathname !== location.pathname) {
                // elsewhere (a new list, the list overview, the login)
                location.href = r.ok ? u.pathname + u.search : form.action;
                return null;
            }
            return r.text();
        }).then(function (html) {
            if (html === null) return;
            var doc = new DOMParser().parseFromString(html, 'text/html');
            var fresh = doc.querySelector('main');
            if (!fresh) throw new Error('no main');
            var cur = document.querySelector('main');
            cur.replaceWith(fresh);
            hooks.forEach(function (fn) { fn(fresh); });
            // keep the keyboard where it was: the same field, or the
            // same form's button (if that form is still there)
            var f = focusForm &&
                fresh.querySelector('form[action="' + CSS.escape(focusForm) + '"]');
            var el = f && (focusName ? f.elements[focusName]
                           : f.querySelector('button'));
            if (el && el.focus && focused && focused !== document.body)
                el.focus({ preventScroll: true });
        }).catch(function () {
            form.classList.remove('busy');
            form.submit();
        });
    });
    return { onSwap: onSwap };
})();

// Flash message (p.flash, from ?ok=<key> after an action): drop the
// parameter from the address bar so a reload does not repeat it, and
// let the message fade after a few seconds.
(function () {
    try {
        var u = new URL(window.location.href);
        if (u.searchParams.has('ok')) {
            u.searchParams.delete('ok');
            history.replaceState(history.state, '', u.pathname + u.search + u.hash);
        }
    } catch (e) { /* ignore */ }
    function fade(root) {
        var flash = root.querySelector('p.flash');
        if (!flash) return;
        setTimeout(function () {
            flash.classList.add('fading');
            setTimeout(function () { flash.remove(); }, 400);
        }, 4000);
    }
    fade(document);
    window.dabsite.onSwap(fade);
})();

// Theme toggle: cycles the user's explicit preference between "light" and
// "dark", persisted in localStorage. Initial state, before any click, comes
// from the OS via the prefers-color-scheme media query (handled in CSS); we
// only set data-theme on <html> once the user has chosen explicitly.
(function () {
    var btn = document.getElementById('theme-toggle');
    if (!btn) return;

    function currentEffective() {
        var t = document.documentElement.getAttribute('data-theme');
        if (t === 'dark' || t === 'light') return t;
        return window.matchMedia('(prefers-color-scheme: dark)').matches
            ? 'dark' : 'light';
    }

    btn.addEventListener('click', function () {
        var next = currentEffective() === 'dark' ? 'light' : 'dark';
        document.documentElement.setAttribute('data-theme', next);
        try { localStorage.setItem('theme', next); } catch (e) { /* ignore */ }
    });
})();

// Main menu: the hidden checkbox (#nav-toggle) opens it without JS; here
// Escape and a click anywhere else close it again, and so does coming
// back to the page through the history (the browser restores :checked).
(function () {
    var toggle = document.getElementById('nav-toggle');
    if (!toggle) return;
    var label = document.querySelector('label[for="nav-toggle"]');
    var links = toggle.parentNode.querySelector('ul.links');
    function inside(el, t) { return el && el.contains(t); }
    document.addEventListener('keydown', function (ev) {
        if (ev.key === 'Escape' && toggle.checked) toggle.checked = false;
    });
    document.addEventListener('click', function (ev) {
        var t = ev.target;
        if (toggle.checked && t !== toggle && !inside(label, t) && !inside(links, t))
            toggle.checked = false;
    });
    window.addEventListener('pageshow', function () { toggle.checked = false; });
})();

// Edit shortcut: on pages with something to edit (a page, a note, the
// diary), F2 or C-x C-f (Emacs' find-file) follows the link marked
// data-edit-shortcut. Not while typing in a field, where the keys
// belong to the field (and the editor's own key bindings).
(function () {
    var link = document.querySelector('a[data-edit-shortcut]');
    if (!link) return;
    var cx = false, cxTimer = null;
    function typing(el) {
        if (!el) return false;
        var tag = el.tagName;
        return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' ||
            el.isContentEditable;
    }
    document.addEventListener('keydown', function (ev) {
        if (ev.isComposing || typing(ev.target)) return;
        var plain = !ev.ctrlKey && !ev.metaKey && !ev.altKey && !ev.shiftKey;
        if (ev.key === 'F2' && plain) {
            ev.preventDefault();
            window.location.href = link.href;
            return;
        }
        var ctrlOnly = ev.ctrlKey && !ev.metaKey && !ev.altKey && !ev.shiftKey;
        var k = (ev.key || '').toLowerCase();
        if (ctrlOnly && k === 'x') {
            // the prefix; C-x outside a field would only cut nothing
            ev.preventDefault();
            cx = true;
            clearTimeout(cxTimer);
            cxTimer = setTimeout(function () { cx = false; }, 2000);
            return;
        }
        if (cx && ctrlOnly && k === 'f') {
            // C-f alone stays the browser's find
            ev.preventDefault();
            cx = false;
            window.location.href = link.href;
            return;
        }
        if (ev.key !== 'Control') cx = false;
    });
})();

// Feed entries: intercept the per-entry mark-read POST so the entry vanishes
// in place. Without JS this still works via a full-page reload.
(function () {
    function bind(form) {
        form.addEventListener('submit', function (ev) {
            // Only handle the "read" action — leaving "unread" as a normal
            // reload keeps the entry visible immediately.
            if (!form.action.endsWith('/read')) return;
            ev.preventDefault();
            fetch(form.action, { method: 'POST', credentials: 'same-origin' })
                .then(function () {
                    var li = form.closest('li.feed-entry');
                    if (li) {
                        li.style.transition = 'opacity 200ms';
                        li.style.opacity = '0';
                        setTimeout(function () { li.remove(); }, 220);
                    }
                })
                .catch(function () { form.submit(); });
        });
    }
    document.querySelectorAll('li.feed-entry form.mark').forEach(bind);

    // Pin / unpin / mark unread reload the page: come back to the same
    // view (category, search, archive) rather than the default one.
    document.querySelectorAll('li.feed-entry form').forEach(function (form) {
        if (form.querySelector('input[name="return"]')) return;
        var r = document.createElement('input');
        r.type = 'hidden';
        r.name = 'return';
        r.value = location.pathname + location.search;
        form.appendChild(r);
    });

    // Clicking the entry link opens the article in a new tab; treat that as
    // having read it. Mark the entry read and remove it in place, same as
    // clicking the ✓ button. Without JS the link still works (the entry
    // simply stays unread until marked explicitly).
    // Long-press on touch devices opens a small sheet showing the
    // entry's date + summary (the same content as the desktop title
    // tooltip). A successful long-press suppresses the click so the
    // link doesn't navigate and the entry isn't marked read.
    var LONG_PRESS_MS = 500;
    var MOVE_TOLERANCE_PX = 10;

    function closeTipSheet() {
        var b = document.querySelector('.tip-sheet-backdrop');
        var s = document.querySelector('.tip-sheet');
        if (b) b.remove();
        if (s) s.remove();
    }
    function showTipSheet(text) {
        closeTipSheet();
        if (!text) return;
        var backdrop = document.createElement('div');
        backdrop.className = 'tip-sheet-backdrop';
        var sheet = document.createElement('div');
        sheet.className = 'tip-sheet';
        var close = document.createElement('button');
        close.type = 'button';
        close.className = 'tip-close';
        close.textContent = 'schliessen';
        var body = document.createElement('div');
        body.textContent = text;
        sheet.appendChild(close);
        sheet.appendChild(body);
        document.body.appendChild(backdrop);
        document.body.appendChild(sheet);
        backdrop.addEventListener('click', closeTipSheet);
        close.addEventListener('click', closeTipSheet);
    }

    document.querySelectorAll('li.feed-entry a.entry-link').forEach(
        function (a) {
            var timer = null;
            var longPressed = false;
            var startX = 0, startY = 0;

            function cancel() {
                if (timer !== null) { clearTimeout(timer); timer = null; }
            }
            a.addEventListener('touchstart', function (ev) {
                longPressed = false;
                var t = ev.touches[0];
                startX = t.clientX; startY = t.clientY;
                cancel();
                timer = setTimeout(function () {
                    longPressed = true;
                    timer = null;
                    showTipSheet(a.getAttribute('title') || '');
                }, LONG_PRESS_MS);
            }, { passive: true });
            a.addEventListener('touchmove', function (ev) {
                var t = ev.touches[0];
                if (Math.abs(t.clientX - startX) > MOVE_TOLERANCE_PX ||
                    Math.abs(t.clientY - startY) > MOVE_TOLERANCE_PX) {
                    cancel();
                }
            }, { passive: true });
            a.addEventListener('touchend', cancel, { passive: true });
            a.addEventListener('touchcancel', cancel, { passive: true });

            a.addEventListener('click', function (ev) {
                if (longPressed) {
                    // Long-press fired: swallow the synthetic click so the
                    // link doesn't navigate and the mark-read below is
                    // skipped. Reset for the next interaction.
                    ev.preventDefault();
                    ev.stopImmediatePropagation();
                    longPressed = false;
                    return;
                }
                var li = a.closest('li.feed-entry');
                if (!li || li.classList.contains('is-read')) return;
                var id = li.getAttribute('data-id');
                if (!id) return;
                fetch('/feeds/entry/' + encodeURIComponent(id) + '/read',
                      { method: 'POST', credentials: 'same-origin',
                        keepalive: true });
                li.style.transition = 'opacity 200ms';
                li.style.opacity = '0';
                setTimeout(function () { li.remove(); }, 220);
            });
        });
})();

// Tracker quick-add: prefix parsing inside the "what" textarea.
//
// Leading tokens (separated by whitespace) are stripped and applied to the
// other fields as the user types:
//   +topic        -> add "topic" to the topics field (a new topic
//                    also gets a button in the topic row)
//   -topic        -> remove "topic" from the topics field
//   !90 / !1:30   -> set duration field
//   !45m / !1h30  -> set duration field
//   YYYYMMDD-HHMM -> set the "when" datetime-local field
(function () {
    var form = document.querySelector('form[data-tracker-add]');
    if (!form) return;
    var what = form.querySelector('textarea[name="text"]');
    var dur  = form.querySelector('input[name="minutes"]');
    var tops = form.querySelector('input[name="topics"]');
    var when = form.querySelector('input[name="completed"]');
    if (!what) return;

    // Topic names follow the instance's capitalization (data-topic-case
    // on the form, mirroring normalize-topic on the server).
    var topicCase = form.getAttribute('data-topic-case');
    function normalizeTopic(name) {
        if (topicCase === 'upper') return name.toUpperCase();
        if (topicCase === 'lower') return name.toLowerCase();
        return name;
    }

    function topicList() {
        return tops.value.split(',').map(function (s) {
            return s.trim();
        }).filter(function (s) { return s.length > 0; });
    }
    function setTopics(arr) {
        tops.value = arr.join(', ');
        syncButtons();
    }
    function hasTopic(name) {
        var lower = name.toLowerCase();
        return topicList().some(function (t) {
            return t.toLowerCase() === lower;
        });
    }
    function addTopic(name) {
        if (hasTopic(name)) return;
        var list = topicList();
        list.push(name);
        setTopics(list);
    }
    function removeTopic(name) {
        setTopics(topicList().filter(function (t) {
            return t.toLowerCase() !== name.toLowerCase();
        }));
    }

    // Known topics: one toggle button each in the row the form ships with.
    var topicRow = form.querySelector('[data-tracker-topics]');
    function topicButtons() {
        if (!topicRow) return [];
        return Array.prototype.slice.call(
            topicRow.querySelectorAll('button[data-topic]'));
    }
    // Canonical spelling of a known topic (case-insensitive), or null.
    function knownTopic(name) {
        var lower = name.toLowerCase();
        var btns = topicButtons();
        for (var i = 0; i < btns.length; i++) {
            var t = btns[i].getAttribute('data-topic');
            if (t.toLowerCase() === lower) return t;
        }
        return null;
    }
    function syncButtons() {
        topicButtons().forEach(function (b) {
            var on = hasTopic(b.getAttribute('data-topic'));
            b.classList.toggle('selected', on);
            b.setAttribute('aria-pressed', on ? 'true' : 'false');
        });
    }
    // Insert a button for a new topic, keeping the row alphabetical.
    function addTopicButton(name) {
        if (!topicRow) return;
        var b = document.createElement('button');
        b.type = 'button';
        b.className = 'tracker-topic-btn';
        b.setAttribute('data-topic', name);
        b.textContent = name;
        var btns = topicButtons(), before = null;
        for (var i = 0; i < btns.length; i++) {
            var t = btns[i].getAttribute('data-topic');
            if (t.localeCompare(name, undefined,
                                { sensitivity: 'base' }) > 0) {
                before = btns[i];
                break;
            }
        }
        topicRow.insertBefore(b, before);
        syncButtons();
    }
    if (topicRow) {
        topicRow.addEventListener('click', function (ev) {
            var b = ev.target.closest('button[data-topic]');
            if (!b) return;
            var name = b.getAttribute('data-topic');
            if (hasTopic(name)) removeTopic(name); else addTopic(name);
        });
    }
    tops.addEventListener('input', syncButtons);
    tops.addEventListener('change', function () {
        var seen = Object.create(null);
        setTopics(topicList().map(normalizeTopic).filter(function (t) {
            if (seen[t]) return false;
            return (seen[t] = true);
        }));
    });
    syncButtons();

    // Mirror of (parse-minutes) in damian-tracker.sld — used to gate the !
    // prefix so a bare "!" followed by an unrelated word doesn't get eaten.
    function looksLikeDuration(s) {
        return /^(\d+:[0-5]?\d|\d+(\.\d+)?h(\d{1,2})?|\d+m|\d+)$/.test(s);
    }

    // Tokens the user declined to turn into new topics. We remember them so
    // typing past the rejection doesn't keep firing confirm() on every input.
    var rejectedTopics = Object.create(null);

    function tryDate(text) {
        var m = text.match(/^(\d{4})(\d{2})(\d{2})-(\d{2})(\d{2})\s+/);
        if (!m) return 0;
        when.value = m[1] + '-' + m[2] + '-' + m[3]
            + 'T' + m[4] + ':' + m[5];
        return m[0].length;
    }
    function tryDuration(text) {
        var m = text.match(/^!(\S+)\s+/);
        if (!m) return 0;
        if (!looksLikeDuration(m[1])) return 0;
        dur.value = m[1];
        return m[0].length;
    }
    function tryTopic(text, sign, action) {
        var re = sign === '+'
            ? /^\+([^\s,]+)\s+/
            : /^-([^\s,]+)\s+/;
        var m = text.match(re);
        if (!m) return 0;
        var name = normalizeTopic(m[1]);
        var known = knownTopic(name);
        if (known) {
            name = known;
        } else if (sign === '-') {
            // Removing something that isn't a topic: leave the text alone
            // unless it's sitting in the topics field.
            if (!hasTopic(name)) return 0;
        } else {
            var key = name.toLowerCase();
            if (rejectedTopics[key]) return 0;
            var ok = window.confirm(
                "Neues Thema «" + name + "» hinzufügen?");
            if (!ok) { rejectedTopics[key] = true; return 0; }
            addTopicButton(name);
        }
        action(name);
        return m[0].length;
    }

    function parse() {
        var text = what.value;
        var changed = false;
        outer: while (true) {
            var n;
            n = tryDate(text);     if (n) { text = text.slice(n); changed = true; continue outer; }
            n = tryDuration(text); if (n) { text = text.slice(n); changed = true; continue outer; }
            n = tryTopic(text, '+', addTopic);
            if (n) { text = text.slice(n); changed = true; continue outer; }
            n = tryTopic(text, '-', removeTopic);
            if (n) { text = text.slice(n); changed = true; continue outer; }
            break;
        }
        if (changed) {
            what.value = text;
            what.setSelectionRange(0, 0);
        }
    }
    what.addEventListener('input', parse);

    // Ctrl/Cmd+Enter from any field inside the add form submits it.
    form.addEventListener('keydown', function (ev) {
        if (ev.key === 'Enter' && (ev.ctrlKey || ev.metaKey)) {
            ev.preventDefault();
            if (typeof form.requestSubmit === 'function') {
                form.requestSubmit();
            } else {
                form.submit();
            }
        }
    });
})();

// Grocery drag-to-reorder using Pointer Events (mouse + touch). Used
// by both the shop-order admin page and the per-list shopping view.
// The drag handle is the leading ⠿ button; tapping elsewhere on the
// row is unaffected.
(function () {
    function setup(list, idAttr, endpoint) {
        function currentOrder() {
            var ids = [];
            list.querySelectorAll('li').forEach(function (li) {
                var id = li.getAttribute(idAttr);
                if (id) ids.push(id);
            });
            return ids;
        }
        function commit() {
            fetch(endpoint, {
                method: 'POST',
                headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
                credentials: 'same-origin',
                body: 'order=' + encodeURIComponent(currentOrder().join(','))
            });
        }
        function bind(handle) {
            handle.addEventListener('pointerdown', function (ev) {
                var dragged = handle.closest('li');
                if (!dragged) return;
                dragged.classList.add('dragging');
                ev.preventDefault();

                function onMove(e2) {
                    var items = list.querySelectorAll('li:not(.dragging)');
                    var placed = false;
                    for (var i = 0; i < items.length; i++) {
                        var sib = items[i];
                        var r = sib.getBoundingClientRect();
                        if (e2.clientY < r.top + r.height / 2) {
                            list.insertBefore(dragged, sib);
                            placed = true;
                            break;
                        }
                    }
                    if (!placed) list.appendChild(dragged);
                }
                function onEnd() {
                    dragged.classList.remove('dragging');
                    document.removeEventListener('pointermove', onMove);
                    document.removeEventListener('pointerup', onEnd);
                    document.removeEventListener('pointercancel', onEnd);
                    commit();
                }
                document.addEventListener('pointermove', onMove);
                document.addEventListener('pointerup', onEnd);
                document.addEventListener('pointercancel', onEnd);
            });
        }
        list.querySelectorAll('.drag-handle').forEach(bind);
    }

    function init(root) {
        var shopList = root.querySelector('ul.grocery-order[data-shop-id]');
        if (shopList) {
            setup(shopList, 'data-item-id',
                  '/grocery/shops/' + shopList.getAttribute('data-shop-id') + '/reorder');
        }
        var listList = root.querySelector('ul.grocery-shopping[data-list-id]');
        if (listList) {
            setup(listList, 'data-entry-id',
                  '/grocery/lists/' + listList.getAttribute('data-list-id') + '/reorder');
        }
    }
    init(document);
    window.dabsite.onSwap(init);
})();

// ===========================================================
// Calendar
// ===========================================================

// Mirror of (dabsite calendar) parse-quick-add. Kept intentionally
// loose; the server is authoritative. This only powers the live
// preview chip so the user sees the parse before they submit.
(function () {
    var input = document.querySelector('[data-cal-input]');
    var preview = document.querySelector('[data-cal-preview]');
    if (!input || !preview) return;

    var WEEKDAYS = {
        mon:1, monday:1, mo:1, montag:1,
        tue:2, tuesday:2, tu:2, di:2, dienstag:2,
        wed:3, wednesday:3, we:3, mi:3, mittwoch:3,
        thu:4, thursday:4, th:4, do:4, donnerstag:4,
        fri:5, friday:5, fr:5, freitag:5,
        sat:6, saturday:6, sa:6, samstag:6, sonnabend:6,
        sun:7, sunday:7, su:7, so:7, sonntag:7
    };
    var WD_CODE = ['MO','TU','WE','TH','FR','SA','SU'];
    var DAILY   = ['daily','täglich','taglich'];
    var WEEKLY  = ['weekly','wöchentlich','wochentlich'];
    var MONTHLY = ['monthly','monatlich'];
    var YEARLY  = ['yearly','annually','jährlich','jahrlich'];
    var ALLDAY  = ['allday','all-day','ganztägig','ganztagig'];
    var EVERY   = ['every','jeden','jede'];
    var FOR     = ['for','für','fur'];
    var TODAY_W = ['today','heute'];
    var TOMORROW_W = ['tomorrow','morgen'];
    var DAYAFT  = ['übermorgen','uebermorgen'];
    var TONIGHT = ['tonight','heute-abend'];
    var YESTER  = ['yesterday','gestern'];
    var IN_W    = ['in'];
    var U_DAY   = ['day','days','tag','tage','tagen'];
    var U_WEEK  = ['week','weeks','woche','wochen'];
    var U_MONTH = ['month','months','monat','monate','monaten'];
    var U_YEAR  = ['year','years','jahr','jahre','jahren'];
    var NEXT_W  = ['next','nächsten','naechsten','nächste','naechste'];

    function inArr(s, arr) { return arr.indexOf(s.toLowerCase()) !== -1; }
    function pad2(n) { return n < 10 ? '0' + n : '' + n; }

    function addDays(d, n) {
        var x = new Date(d.getFullYear(), d.getMonth(), d.getDate() + n);
        return x;
    }
    function addMonths(d, n) {
        var y = d.getFullYear(), m = d.getMonth() + n, day = d.getDate();
        var ny = y + Math.floor(m / 12), nm = ((m % 12) + 12) % 12;
        var lastDay = new Date(ny, nm + 1, 0).getDate();
        return new Date(ny, nm, Math.min(day, lastDay));
    }
    function addYears(d, n) {
        return new Date(d.getFullYear() + n, d.getMonth(), d.getDate());
    }
    function isoWeekday(d) {
        var w = d.getDay(); // 0=Sun..6=Sat
        return w === 0 ? 7 : w;
    }
    function fmtDate(d) {
        return d.getFullYear() + '-' + pad2(d.getMonth() + 1) + '-' + pad2(d.getDate());
    }
    function fmtTime(h, m) { return pad2(h) + ':' + pad2(m); }

    function nextWdOnOrAfter(today, wd) {
        var cur = isoWeekday(today);
        var delta = ((wd - cur) % 7 + 7) % 7;
        return addDays(today, delta);
    }
    function nextWdStrict(today, wd) {
        var cur = isoWeekday(today);
        var delta = ((wd - cur) % 7 + 7) % 7;
        return addDays(today, delta === 0 ? 7 : delta);
    }

    function parseClock(s) {
        var p = s.split(':');
        if (p.length !== 2) return null;
        if (!/^\d+$/.test(p[0]) || !/^\d+$/.test(p[1])) return null;
        var h = +p[0], m = +p[1];
        if (h < 0 || h > 23 || m < 0 || m > 59) return null;
        return [h, m];
    }
    function tryHHMM(s) {
        if (!/^\d{4}$/.test(s)) return null;
        var h = +s.slice(0, 2), m = +s.slice(2, 4);
        if (h > 23 || m > 59) return null;
        return [h, m];
    }
    function tryRange(s) {
        var p = s.split('-');
        if (p.length !== 2) return null;
        var a = parseClock(p[0]), b = parseClock(p[1]);
        return (a && b) ? { time: a, end: b } : null;
    }
    function tryTime(s) {
        var r = tryRange(s);
        if (r) return r;
        var c = parseClock(s);
        if (c) return { time: c };
        var h = tryHHMM(s);
        if (h) return { time: h };
        return null;
    }
    function tryDuration(s) {
        if (s.length < 2) return null;
        var last = s.charAt(s.length - 1);
        var head = s.slice(0, -1);
        if (last === 'h') {
            if (head.indexOf(':') >= 0) {
                var p = head.split(':');
                if (p.length === 2 && /^\d+$/.test(p[0]) && /^\d+$/.test(p[1])) {
                    var hh = +p[0], mm = +p[1];
                    if (mm < 60) return hh * 60 + mm;
                }
                return null;
            }
            var v = parseFloat(head);
            if (!isNaN(v) && v >= 0) return Math.round(v * 60);
            return null;
        }
        if (last === 'm') {
            var v2 = parseInt(head, 10);
            if (!isNaN(v2) && v2 >= 0 && /^\d+$/.test(head)) return v2;
            return null;
        }
        return null;
    }
    function tryIsoDate(s) {
        var m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(s);
        if (!m) return null;
        var d = new Date(+m[1], +m[2] - 1, +m[3]);
        if (isNaN(d.getTime())) return null;
        return d;
    }
    function tryDotted(s, today) {
        var sep = s.indexOf('.') >= 0 ? '.' : (s.indexOf('/') >= 0 ? '/' : null);
        if (!sep) return null;
        var p = s.split(sep).filter(function (x) { return x !== ''; });
        if (!(p.length === 2 || p.length === 3)) return null;
        if (!p.every(function (x) { return /^\d+$/.test(x); })) return null;
        var d = +p[0], m = +p[1];
        var y = p.length === 3 ? +p[2] : today.getFullYear();
        var dt = new Date(y, m - 1, d);
        if (isNaN(dt.getTime()) || dt.getMonth() !== m - 1) return null;
        return dt;
    }
    function tryDateKW(t, today) {
        if (inArr(t, TODAY_W))    return { date: today };
        if (inArr(t, TOMORROW_W)) return { date: addDays(today, 1) };
        if (inArr(t, DAYAFT))     return { date: addDays(today, 2) };
        if (inArr(t, YESTER))     return { date: addDays(today, -1) };
        if (inArr(t, TONIGHT))    return { date: today, time: [20, 0] };
        var wd = WEEKDAYS[t.toLowerCase()];
        if (wd) return { date: nextWdOnOrAfter(today, wd) };
        return null;
    }
    function unitFreq(t) {
        if (inArr(t, U_DAY))   return 'DAILY';
        if (inArr(t, U_WEEK))  return 'WEEKLY';
        if (inArr(t, U_MONTH)) return 'MONTHLY';
        if (inArr(t, U_YEAR))  return 'YEARLY';
        return null;
    }
    function tryRecur(t) {
        if (inArr(t, DAILY))   return 'FREQ=DAILY';
        if (inArr(t, WEEKLY))  return 'FREQ=WEEKLY';
        if (inArr(t, MONTHLY)) return 'FREQ=MONTHLY';
        if (inArr(t, YEARLY))  return 'FREQ=YEARLY';
        return null;
    }

    function parse(text) {
        text = text || '';
        var atIdx = text.indexOf('@');
        var location = atIdx >= 0 ? text.slice(atIdx + 1).trim() : '';
        var rest = atIdx >= 0 ? text.slice(0, atIdx) : text;
        var tokens = rest.split(/\s+/).filter(function (x) { return x !== ''; });
        var today = new Date(); today.setHours(0, 0, 0, 0);

        var R = { allDay: false };
        var titleTokens = [];

        function set(k, v) { if (R[k] == null) R[k] = v; }

        var i = 0;
        while (i < tokens.length) {
            var t = tokens[i];
            var t2 = tokens[i + 1], t3 = tokens[i + 2];

            if (t.charAt(0) === '#') {
                set('category', t.slice(1));
                i++; continue;
            }
            if (inArr(t, ALLDAY)) { R.allDay = true; i++; continue; }

            // every <weekday>, every <N> <unit>, every <unit>
            if (inArr(t, EVERY)) {
                var wd = t2 && WEEKDAYS[t2.toLowerCase()];
                if (wd) {
                    set('rrule', 'FREQ=WEEKLY;BYDAY=' + WD_CODE[wd - 1]);
                    set('date', nextWdOnOrAfter(today, wd));
                    i += 2; continue;
                }
                if (t2 && t3 && /^\d+$/.test(t2)) {
                    var f = unitFreq(t3);
                    if (f) {
                        set('rrule', 'FREQ=' + f + ';INTERVAL=' + t2);
                        i += 3; continue;
                    }
                }
                if (t2) {
                    var f2 = unitFreq(t2);
                    if (f2) { set('rrule', 'FREQ=' + f2); i += 2; continue; }
                }
            }

            // in N <unit>
            if (inArr(t, IN_W) && t2 && t3 && /^\d+$/.test(t2)) {
                var n = +t2;
                if (inArr(t3, U_DAY))   { set('date', addDays(today, n));      i += 3; continue; }
                if (inArr(t3, U_WEEK))  { set('date', addDays(today, 7 * n));  i += 3; continue; }
                if (inArr(t3, U_MONTH)) { set('date', addMonths(today, n));    i += 3; continue; }
                if (inArr(t3, U_YEAR))  { set('date', addYears(today, n));     i += 3; continue; }
            }

            // for N
            if (inArr(t, FOR) && t2) {
                var d = tryDuration(t2);
                if (d != null) { set('duration', d); i += 2; continue; }
            }

            // next <weekday>
            if (inArr(t, NEXT_W) && t2 && WEEKDAYS[t2.toLowerCase()]) {
                set('date', nextWdStrict(today, WEEKDAYS[t2.toLowerCase()]));
                i += 2; continue;
            }

            var r = tryRecur(t);
            if (r) { set('rrule', r); i++; continue; }

            var dk = tryDateKW(t, today);
            if (dk) {
                if (dk.date) set('date', dk.date);
                if (dk.time) set('time', dk.time);
                i++; continue;
            }
            var iso = tryIsoDate(t);
            if (iso) { set('date', iso); i++; continue; }
            var dot = tryDotted(t, today);
            if (dot) { set('date', dot); i++; continue; }
            var tm = tryTime(t);
            if (tm) {
                if (tm.time) set('time', tm.time);
                if (tm.end)  set('endTime', tm.end);
                i++; continue;
            }
            var du = tryDuration(t);
            if (du != null) { set('duration', du); i++; continue; }

            titleTokens.push(t);
            i++;
        }

        R.title    = titleTokens.join(' ').trim();
        R.location = location;
        return R;
    }

    function render(r) {
        if (!r.title && !r.date && !r.time) { preview.innerHTML = ''; return; }
        var parts = [];
        if (r.title)    parts.push('<span class="pv-chip">' + escapeHtml(r.title) + '</span>');
        if (r.date) {
            parts.push('<span class="pv-chip">' + fmtDate(r.date) + '</span>');
        }
        if (r.allDay) {
            parts.push('<span class="pv-chip">ganztägig</span>');
        } else if (r.time) {
            var s = fmtTime(r.time[0], r.time[1]);
            if (r.endTime) s += '–' + fmtTime(r.endTime[0], r.endTime[1]);
            else if (r.duration) s += ' +' + r.duration + 'm';
            parts.push('<span class="pv-chip">' + s + '</span>');
        }
        if (r.rrule)    parts.push('<span class="pv-chip">' + escapeHtml(r.rrule) + '</span>');
        if (r.category) parts.push('<span class="pv-chip">#' + escapeHtml(r.category) + '</span>');
        if (r.location) parts.push('<span class="pv-chip">@ ' + escapeHtml(r.location) + '</span>');
        preview.innerHTML = parts.join(' ');
    }
    function escapeHtml(s) {
        return String(s).replace(/[&<>"']/g, function (c) {
            return { '&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;' }[c];
        });
    }

    var timer = null;
    function schedule() {
        if (timer) clearTimeout(timer);
        timer = setTimeout(function () { render(parse(input.value)); }, 60);
    }
    input.addEventListener('input', schedule);
    schedule();
})();

// FAB + bottom-sheet promotion on narrow viewports. With JS off, the
// quick-add form is just inline at the top of the page — fully usable.
(function () {
    var form = document.querySelector('form.cal-add');
    if (!form) return;

    // Only promote on small viewports.
    var mq = window.matchMedia('(max-width: 40rem)');
    if (!mq.matches) return;

    var input = form.querySelector('[data-cal-input]');

    var fab = document.createElement('button');
    fab.type = 'button';
    fab.className = 'cal-fab';
    fab.setAttribute('aria-label', 'Termin erfassen');
    fab.textContent = '+';
    document.body.appendChild(fab);

    // Hide the inline form; it reappears as a sheet.
    form.style.display = 'none';

    function open() {
        form.style.display = '';
        document.body.classList.add('cal-sheet-open', 'cal-sheet-backdrop');
        setTimeout(function () { if (input) input.focus(); }, 50);
    }
    function close() {
        document.body.classList.remove('cal-sheet-open', 'cal-sheet-backdrop');
        form.style.display = 'none';
    }
    fab.addEventListener('click', open);
    document.addEventListener('click', function (ev) {
        if (!document.body.classList.contains('cal-sheet-open')) return;
        var t = ev.target;
        if (form.contains(t) || t === fab) return;
        close();
    });
    document.addEventListener('keydown', function (ev) {
        if (ev.key === 'Escape' &&
            document.body.classList.contains('cal-sheet-open')) close();
    });
})();

// Keyboard nav on the calendar page: j = prev, k/l = next, t = today,
// y / m / w / a = switch view. Ignored when typing in an input.
(function () {
    if (!document.body.classList.contains('calendar-page')) return;

    function curView() {
        var m = /[?&]view=([a-z]+)/.exec(window.location.search);
        return m ? m[1] : 'agenda';
    }
    function go(href) { window.location.href = href; }
    function navLink(rel) {
        // Reuse the prev/today/next anchors already in the page.
        var nav = document.querySelector('nav.cal-nav');
        if (!nav) return null;
        var as = nav.querySelectorAll('a');
        if (rel === 'prev')  return as[0];
        if (rel === 'today') return as[1];
        if (rel === 'next')  return as[2];
        return null;
    }

    document.addEventListener('keydown', function (ev) {
        var tag = (ev.target && ev.target.tagName) || '';
        if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
        if (ev.ctrlKey || ev.metaKey || ev.altKey) return;
        var a;
        switch (ev.key) {
            case 'j': a = navLink('prev');  break;
            case 'k':
            case 'l': a = navLink('next');  break;
            case 't': a = navLink('today'); break;
            case 'y': go('/calendar?view=year');   return;
            case 'm': go('/calendar?view=month');  return;
            case 'w': go('/calendar?view=week');   return;
            case 'a': go('/calendar?view=agenda'); return;
            default: return;
        }
        if (a) { ev.preventDefault(); go(a.getAttribute('href')); }
    });
})();

// Calendar colours are user data, so the pages carry them as data-bg /
// data-border-left attributes: the CSP (style-src 'self') blocks style=""
// attributes, but not styles set from a same-origin script.
(function () {
    document.querySelectorAll('[data-bg]').forEach(function (el) {
        el.style.background = el.getAttribute('data-bg');
    });
    document.querySelectorAll('[data-border-left]').forEach(function (el) {
        el.style.borderLeftColor = el.getAttribute('data-border-left');
    });
})();

// Text editors: key bindings for large textareas (textarea[data-editor]:
// notes, pages, poll options). Per form, optional hooks:
//   select[data-keymap-select]  keymap chooser (un-hidden by JS)
//   [data-editor-mode]          status line for modes and messages
//   [data-editor-cancel]        where :q / C-x C-c go
//   form[data-editor-saved]     path a successful save redirects to; with
//                               it the "save" shortcuts post in the
//                               background, without it they submit
// Three keymaps, chosen in the toolbar and remembered per browser:
//   standard  the browser's own bindings, plus Ctrl/Cmd+S to save
//   emacs     C-f/b/n/p/a/e, M-f/b, M-< M->, C-v M-v C-l, C-d M-d M-DEL,
//             C-k C-w M-w C-y (kill ring; C-k kills the region while the
//             mark is set, since browsers keep Ctrl+W for closing tabs), C-SPC C-g (mark), C-s/C-r
//             (incremental search), C-t C-o, M-u/l/c, C-/ (undo),
//             C-x C-s (save), C-x u, C-x h, C-x C-x, C-x C-c (leave)
//   vim       normal / insert / visual / visual-line modes, counts,
//             motions (h j k l w b e W B E 0 ^ $ gg G { } f t F T ; ,
//             n N), operators d c y with motions and text objects
//             (iw aw i" a" i( a( ...), x X D C s S Y p P J r ~ u C-r,
//             o O i a I A, / ? search, :w :wq :x :q :q! :<line>, ZZ ZQ
// All edits go through execCommand('insertText') so the browser's own
// undo history keeps working. "Save" shortcuts (C-x C-s, :w, Ctrl+S)
// post the form in the background and stay in the editor; the Save
// button, :wq and ZZ submit normally. Without JS the textarea is plain.
(function () {
    document.querySelectorAll('textarea[data-editor]').forEach(initEditor);
    function initEditor(ta) {
        if (!ta.form) return;
        var form = ta.form;
        var select = form.querySelector('select[data-keymap-select]');
        var modeEl = form.querySelector('[data-editor-mode]') ||
            document.createElement('span');
        var cancelLink = form.querySelector('[data-editor-cancel]');
        var STORE = 'editor-keymap';
        var keymap = 'standard';

        // ---- saving, leaving, unsaved-changes guard ---------------------
        // The whole form counts (a page's title and format too).
        function snapshot() { return new URLSearchParams(new FormData(form)).toString(); }
        var initial = snapshot(), submitting = false, discard = false;
        form.addEventListener('submit', function () { submitting = true; });
        window.addEventListener('beforeunload', function (ev) {
            if (submitting || discard || !dirty()) return;
            ev.preventDefault();
            ev.returnValue = '';
        });
        function dirty() { return snapshot() !== initial; }
        function save() {
            if (form.requestSubmit) form.requestSubmit();
            else { submitting = true; form.submit(); }
        }
        function quit(force) {
            if (force) discard = true;
            window.location.href = cancelLink ? cancelLink.href : '/';
        }
        function saveInPlace() {
            var action = form.getAttribute('action') || '';
            var view = form.getAttribute('data-editor-saved');
            // A new note has no name yet, a new poll no page: only the
            // normal submit leads anywhere.
            if (!view) { save(); return; }
            if (!form.reportValidity()) return;
            var text = snapshot();
            message('Speichern…');
            fetch(action, {
                method: 'POST',
                credentials: 'same-origin',
                body: new URLSearchParams(text)
            }).then(function (r) {
                // Success redirects to the saved view; an expired login lands
                // on /login instead, which must not count as saved.
                if (r.ok && new URL(r.url, location.href).pathname === view) {
                    initial = text;
                    message('Gespeichert ' + new Date().toLocaleTimeString('de-CH'));
                } else {
                    message('Speichern fehlgeschlagen (HTTP ' + r.status + '), bitte mit der Schaltfläche speichern');
                }
            }).catch(function () {
                message('Speichern fehlgeschlagen, bitte mit der Schaltfläche speichern');
            });
        }

        // ---- status line: mode, transient messages, minibuffer ----------
        var modeText = '', msgText = '', msgTimer = null, mb = null;
        function paint() {
            modeEl.textContent = mb ? mb.prompt + mb.text + '▏'
                : msgTimer ? msgText : modeText;
        }
        function setMode(t) {
            // A changed mode replaces a transient message ("-- INSERT --" must
            // not hide behind "Quit"); an unchanged one leaves it showing.
            if (t !== modeText) { clearTimeout(msgTimer); msgTimer = null; }
            modeText = t;
            paint();
        }
        function message(t) {
            msgText = t;
            clearTimeout(msgTimer);
            msgTimer = setTimeout(function () { msgTimer = null; paint(); }, 3000);
            paint();
        }
        // The minibuffer reads a line (vim : / ?, emacs isearch) in the
        // status line while keys keep arriving at the textarea, so the
        // textarea keeps focus and its selection (the match) stays visible.
        function mbOpen(o) { o.text = ''; mb = o; clearTimeout(msgTimer); msgTimer = null; paint(); }
        function mbClose() { mb = null; refreshMode(); }
        // Returns false when the key ended the minibuffer and should still
        // run as a command (emacs: any other command key ends isearch).
        function mbKey(ev, name) {
            var m = mb;
            if (name === 'Enter') { mbClose(); m.enter(m.text); return true; }
            if (name === 'Escape' || name === 'C-g' || name === 'C-[') {
                mbClose(); m.cancel(); return true;
            }
            if (name === 'Backspace') {
                if (m.text === '' && m.emptyCancel) { mbClose(); m.cancel(); return true; }
                m.text = m.text.slice(0, -1);
                if (m.change) m.change(m.text);
            } else if (m.key && m.key(name)) {
                // handled
            } else if (ev.key.length === 1 && !/^(C-|M-|s-)/.test(name)) {
                m.text += ev.key;
                if (m.change) m.change(m.text);
            } else if (m.passThrough) {
                mbClose(); m.enter(m.text); return false;
            }
            if (mb === m) paint();
            return true;
        }

        // ---- text helpers -----------------------------------------------
        var WORD_RE = /[\p{L}\p{N}_]/u;
        function isWord(c) { return c !== undefined && WORD_RE.test(c); }
        function isSpace(c) { return c === ' ' || c === '\t' || c === '\n' || c === '\r'; }
        function lineStart(s, p) { return p <= 0 ? 0 : s.lastIndexOf('\n', p - 1) + 1; }
        function lineEnd(s, p) { var i = s.indexOf('\n', p); return i < 0 ? s.length : i; }
        function firstNonBlank(s, p) {
            var i = lineStart(s, p), e = lineEnd(s, p);
            while (i < e && (s[i] === ' ' || s[i] === '\t')) i++;
            return i;
        }
        function indentOf(s, p) { return s.slice(lineStart(s, p), firstNonBlank(s, p)); }
        function lineAt(s, n) {             // start of 1-based line n (clamped)
            var p = 0;
            for (var i = 1; i < n; i++) {
                var e = s.indexOf('\n', p);
                if (e < 0) break;
                p = e + 1;
            }
            return p;
        }
        function linesDown(s, p, k) {
            for (var i = 0; i < k; i++) {
                var e = lineEnd(s, p);
                if (e >= s.length) break;
                p = e + 1;
            }
            return p;
        }
        // Vertical move by n logical lines, keeping a goal column in st.goal.
        function vmove(s, p, n, st) {
            var cur = lineStart(s, p);
            if (st.goal === null) st.goal = p - cur;
            for (var i = 0; i < Math.abs(n); i++) {
                if (n > 0) {
                    var le = lineEnd(s, cur);
                    if (le >= s.length) break;
                    cur = le + 1;
                } else {
                    if (cur === 0) break;
                    cur = lineStart(s, cur - 1);
                }
            }
            return Math.min(cur + st.goal, lineEnd(s, cur));
        }
        function fwdWord(s, p) {
            while (p < s.length && !isWord(s[p])) p++;
            while (p < s.length && isWord(s[p])) p++;
            return p;
        }
        function backWord(s, p) {
            while (p > 0 && !isWord(s[p - 1])) p--;
            while (p > 0 && isWord(s[p - 1])) p--;
            return p;
        }
        function swapCase(t) {
            return Array.from(t).map(function (c) {
                var u = c.toUpperCase();
                return c === u ? c.toLowerCase() : u;
            }).join('');
        }
        // Literal search with smartcase and wrap-around; -1 when absent.
        function findText(s, t, from, dir) {
            if (!t) return -1;
            var cs = t !== t.toLowerCase();
            var hay = cs ? s : s.toLowerCase(), needle = cs ? t : t.toLowerCase();
            var i = dir > 0 ? hay.indexOf(needle, Math.max(0, from))
                : (from < 0 ? -1 : hay.lastIndexOf(needle, from));
            if (i < 0) i = dir > 0 ? hay.indexOf(needle) : hay.lastIndexOf(needle);
            return i;
        }

        // ---- textarea plumbing --------------------------------------------
        var internal = false;
        function point() {
            return ta.selectionDirection === 'backward' ? ta.selectionStart : ta.selectionEnd;
        }
        function setCaret(p) { ta.setSelectionRange(p, p); }
        function edit(from, to, text) {
            if (from === to && text === '') return;
            ta.focus();
            ta.setSelectionRange(from, to);
            internal = true;
            var ok = false;
            try {
                ok = document.execCommand(text === '' ? 'delete' : 'insertText', false, text);
            } catch (e) { ok = false; }
            internal = false;
            if (!ok) {
                ta.setRangeText(text, from, to, 'end');
                ta.dispatchEvent(new Event('input', { bubbles: true }));
            }
        }
        function hist(cmd) {
            ta.focus();
            internal = true;
            try { document.execCommand(cmd); } catch (e) { /* ignore */ }
            internal = false;
        }
        function clip(t) {
            try {
                if (navigator.clipboard) navigator.clipboard.writeText(t).catch(function () {});
            } catch (e) { /* ignore */ }
        }
        // Scrolling: browsers do not reliably scroll a textarea to a caret set
        // from script, so measure the caret with an off-screen mirror.
        var mirror = null;
        var MIRROR_PROPS = ['fontFamily', 'fontSize', 'fontWeight', 'fontStyle',
            'lineHeight', 'letterSpacing', 'wordSpacing', 'tabSize', 'textTransform',
            'paddingTop', 'paddingRight', 'paddingBottom', 'paddingLeft',
            'whiteSpace', 'overflowWrap', 'wordBreak'];
        function caretBox(p) {
            if (!mirror) {
                mirror = document.createElement('div');
                mirror.setAttribute('aria-hidden', 'true');
                document.body.appendChild(mirror);
            }
            var cs = getComputedStyle(ta), st = mirror.style;
            MIRROR_PROPS.forEach(function (k) { st[k] = cs[k]; });
            st.position = 'absolute'; st.visibility = 'hidden';
            st.top = '0'; st.left = '-10000px'; st.border = '0';
            st.boxSizing = 'border-box'; st.width = ta.clientWidth + 'px';
            mirror.textContent = ta.value.slice(0, p);
            var span = document.createElement('span');
            span.textContent = '​';
            mirror.appendChild(span);
            return { top: span.offsetTop, height: span.offsetHeight || 16 };
        }
        function reveal(p) {
            var r = caretBox(p);
            if (r.top - r.height < ta.scrollTop) ta.scrollTop = Math.max(0, r.top - r.height);
            else if (r.top + 2 * r.height > ta.scrollTop + ta.clientHeight)
                ta.scrollTop = r.top + 2 * r.height - ta.clientHeight;
        }
        function scrollTo(p, where) {
            var r = caretBox(p);
            ta.scrollTop = where === 'top' ? r.top - r.height
                : where === 'bottom' ? r.top + 2 * r.height - ta.clientHeight
                : r.top - (ta.clientHeight - r.height) / 2;
        }
        function pageLines() {
            var r = caretBox(0);
            return Math.max(1, Math.floor(ta.clientHeight / r.height) - 2);
        }

        // Key names: "a", "A", "$", "Enter", "C-a", "M-f", "C-/", "M-<", "C-SPC",
        // "M-DEL". AltGr (Ctrl+Alt on Windows) counts as no modifier, so
        // layouts that need it for { [ @ \ still type. Cmd gives "s-...",
        // which no keymap binds (browser shortcuts keep working on macOS).
        function keyName(ev) {
            var k = ev.key;
            var altGr = ev.getModifierState && ev.getModifierState('AltGraph');
            var ctrl = ev.ctrlKey && !altGr, alt = ev.altKey && !altGr;
            // macOS Option+letter yields a symbol or dead key: use the key cap.
            if (alt && /^Key[A-Z]$/.test(ev.code) && !/^[a-zA-Z]$/.test(k)) k = ev.code.charAt(3);
            if (!k || k === 'Dead' || k === 'Unidentified' || k === 'Process' ||
                /^(Control|Shift|Alt|AltGraph|Meta|OS|CapsLock|Fn)$/.test(k)) return null;
            if (ev.metaKey) return 's-' + k;
            if (ctrl || alt) {
                if (/^[a-zA-Z]$/.test(k)) k = k.toLowerCase();
                else if (k === ' ') k = 'SPC';
                else if (k === 'Backspace') k = 'DEL';
            }
            return (ctrl ? 'C-' : '') + (alt ? 'M-' : '') + k;
        }

        // ---- emacs --------------------------------------------------------
        var E = { mark: null, prefix: null, lastKill: false, kill: '', goal: null, lastSearch: '' };
        function moveTo(p) {
            if (E.mark !== null && E.mark !== p)
                ta.setSelectionRange(Math.min(p, E.mark), Math.max(p, E.mark),
                                     p < E.mark ? 'backward' : 'forward');
            else setCaret(p);
        }
        function eMove(f) { return function (s, p) { moveTo(f(s, p)); }; }
        function killRange(from, to, prepend) {
            if (from < to) {
                var t = ta.value.slice(from, to);
                E.kill = E.lastKill ? (prepend ? t + E.kill : E.kill + t) : t;
                clip(E.kill);
                E.mark = null;
                edit(from, to, '');
            }
            return 'kill';
        }
        function caseWord(f) {
            return function (s, p) {
                E.mark = null;
                var q = fwdWord(s, p);
                if (q > p) { edit(p, q, f(s.slice(p, q))); setCaret(q); }
            };
        }
        function setMark(s, p) { E.mark = p; setCaret(p); message('Markierung gesetzt'); }
        function undo() { E.mark = null; hist('undo'); }
        function isearch(dir) {
            var origin = point(), m = -1, failing = false;
            E.mark = null;
            setCaret(origin);
            function show() {
                if (m >= 0 && o.text) { ta.setSelectionRange(m, m + o.text.length); reveal(m); }
                o.prompt = (failing ? 'Nicht gefunden: ' : '') +
                    (dir < 0 ? 'Suche rückwärts: ' : 'Suche: ');
            }
            function look(from) {
                var i = findText(ta.value, o.text, from, dir);
                if (i >= 0) { m = i; failing = false; } else failing = true;
            }
            var o = {
                prompt: '', passThrough: true,
                change: function (t) {
                    if (!t) { m = -1; failing = false; setCaret(origin); }
                    else look(dir > 0 ? origin : origin - 1);
                    show();
                },
                key: function (name) {
                    if (name !== 'C-s' && name !== 'C-r') return false;
                    dir = name === 'C-s' ? 1 : -1;
                    if (!o.text) {
                        o.text = E.lastSearch;
                        if (o.text) look(dir > 0 ? origin : origin - 1);
                    } else {
                        look(m < 0 ? origin : (dir > 0 ? m + 1 : m - 1));
                    }
                    show();
                    return true;
                },
                enter: function (t) {
                    if (m >= 0 && t) {
                        E.lastSearch = t;
                        setCaret(dir > 0 ? m + t.length : m);
                    } else setCaret(origin);
                },
                cancel: function () { setCaret(origin); }
            };
            mbOpen(o);
            show();
            paint();
        }
        var emacsCmds = {
            'C-f': eMove(function (s, p) { return Math.min(s.length, p + 1); }),
            'C-b': eMove(function (s, p) { return Math.max(0, p - 1); }),
            'C-a': eMove(lineStart),
            'C-e': eMove(lineEnd),
            'M-f': eMove(fwdWord),
            'M-b': eMove(backWord),
            'M-<': eMove(function () { return 0; }),
            'M->': eMove(function (s) { return s.length; }),
            'C-n': function (s, p) { moveTo(vmove(s, p, 1, E)); return 'vertical'; },
            'C-p': function (s, p) { moveTo(vmove(s, p, -1, E)); return 'vertical'; },
            'C-v': function (s, p) {
                var q = vmove(s, p, pageLines(), E); moveTo(q); scrollTo(q, 'top'); return 'vertical';
            },
            'M-v': function (s, p) {
                var q = vmove(s, p, -pageLines(), E); moveTo(q); scrollTo(q, 'bottom'); return 'vertical';
            },
            'C-l': function (s, p) { scrollTo(p, 'center'); },
            'C-d': function (s, p) { E.mark = null; if (p < s.length) edit(p, p + 1, ''); },
            'M-d': function (s, p) { return killRange(p, fwdWord(s, p), false); },
            'M-DEL': function (s, p) { return killRange(backWord(s, p), p, true); },
            'C-k': function (s, p) {
                // With the mark set, C-k kills the region: browsers never pass
                // Ctrl+W to a page (it closes the tab), so C-w is unusable.
                if (E.mark !== null)
                    return killRange(Math.min(p, E.mark), Math.max(p, E.mark), false);
                var le = lineEnd(s, p);
                return killRange(p, le === p ? Math.min(s.length, p + 1) : le, false);
            },
            'C-w': function (s, p) {
                if (E.mark === null) { message('Keine Markierung gesetzt, also kein Bereich'); return; }
                return killRange(Math.min(p, E.mark), Math.max(p, E.mark), false);
            },
            'M-w': function (s, p) {
                if (E.mark === null) { message('Keine Markierung gesetzt, also kein Bereich'); return; }
                E.kill = s.slice(Math.min(p, E.mark), Math.max(p, E.mark));
                clip(E.kill);
                E.mark = null;
                setCaret(p);
                message('Kopiert');
            },
            'C-y': function (s, p) { E.mark = null; if (E.kill) edit(p, p, E.kill); },
            'C-SPC': setMark,
            'C-@': setMark,
            'C-g': function (s, p) { E.mark = null; setCaret(p); message('Abbruch'); },
            'C-/': undo,
            'C-_': undo,
            'C-o': function (s, p) { E.mark = null; edit(p, p, '\n'); setCaret(p); },
            'C-t': function (s, p) {
                E.mark = null;
                var a = p === lineEnd(s, p) ? p - 1 : p;
                if (a < 1 || a >= s.length) return;
                edit(a - 1, a + 1, s[a] + s[a - 1]);
                setCaret(a + 1);
            },
            'M-u': caseWord(function (t) { return t.toUpperCase(); }),
            'M-l': caseWord(function (t) { return t.toLowerCase(); }),
            'M-c': caseWord(function (t) {
                var i = t.search(WORD_RE);
                return i < 0 ? t : t.slice(0, i) + t.charAt(i).toUpperCase() + t.slice(i + 1).toLowerCase();
            }),
            'C-s': function () { isearch(1); return 'search'; },
            'C-r': function () { isearch(-1); return 'search'; },
            'C-x': function () { E.prefix = 'C-x'; refreshMode(); return 'prefix'; }
        };
        var emacsCx = {
            'C-s': function () { saveInPlace(); },
            'u': undo,
            'C-c': function () { quit(false); },
            'h': function (s) { E.mark = s.length; moveTo(0); },
            'C-x': function (s, p) {
                if (E.mark === null) { message('Keine Markierung gesetzt'); return; }
                var m = E.mark; E.mark = p; moveTo(m);
            }
        };
        function emacsKey(ev, name) {
            var s = ta.value, p = point(), f, r;
            if (E.prefix) {
                E.prefix = null;
                refreshMode();
                ev.preventDefault();
                f = emacsCx[name];
                if (f) f(s, p); else message('C-x ' + name + ' ist nicht belegt');
                E.goal = null;
                E.lastKill = false;
                return;
            }
            f = emacsCmds[name];
            if (!f) { E.goal = null; E.lastKill = false; return; }
            ev.preventDefault();
            r = f(s, p);
            if (r !== 'vertical') E.goal = null;
            if (r !== 'prefix') E.lastKill = r === 'kill';
            if (!mb) reveal(point());
        }

        // ---- vim ----------------------------------------------------------
        var V = { mode: 'normal', count: '', op: null, opCount: '', pending: null,
                  reg: { text: '', lw: false }, anchor: 0, cur: 0, goal: null,
                  keepGoal: false, lastFind: null, lastSearch: null };
        var VCTRL = { 'C-r': 1, 'C-d': 1, 'C-u': 1, 'C-f': 1, 'C-b': 1, 'C-[': 1 };
        var PAIRS = { '(': '()', ')': '()', b: '()', '{': '{}', '}': '{}', B: '{}',
                      '[': '[]', ']': '[]', '<': '<>', '>': '<>' };

        function vimReset() { V.count = ''; V.opCount = ''; V.op = null; V.pending = null; }
        function vimCount() { return (parseInt(V.opCount, 10) || 1) * (parseInt(V.count, 10) || 1); }
        function vimHasCount() { return !!(V.count || V.opCount); }
        function clampN(s, p) {             // normal mode: caret sits on a char
            var ls = lineStart(s, p), le = lineEnd(s, p);
            return p >= le && le > ls ? le - 1 : p;
        }
        function vimRefresh() {
            ta.classList.toggle('vim-normal', keymap === 'vim' && V.mode !== 'insert');
            var label = { normal: '-- NORMAL --', insert: '-- EINFÜGEN --',
                          visual: '-- VISUELL --', vline: '-- VISUELL ZEILE --' }[V.mode];
            var pend = V.opCount + (V.op || '') + V.count + (V.pending || '');
            setMode(label + (pend ? '   ' + pend : ''));
        }
        function showVisual() {
            var s = ta.value, a = Math.min(V.anchor, V.cur), b = Math.max(V.anchor, V.cur), st, en;
            if (V.mode === 'vline') { st = lineStart(s, a); en = Math.min(s.length, lineEnd(s, b) + 1); }
            else { st = a; en = Math.min(s.length, b + 1); }
            ta.setSelectionRange(st, en, V.cur < V.anchor ? 'backward' : 'forward');
        }
        function vimInsert(p) { V.mode = 'insert'; vimReset(); setCaret(p); }
        function vimToNormal() {
            var s = ta.value, p = ta.selectionStart;
            if (V.mode === 'insert' && p > lineStart(s, p)) p--;
            V.mode = 'normal';
            vimReset();
            setCaret(p);
        }
        function cls(c, big) {
            if (c === undefined || isSpace(c)) return 0;
            return big ? 1 : (isWord(c) ? 1 : 2);
        }
        function wordFwd(s, p, big) {
            var n = s.length, c = cls(s[p], big);
            if (c) while (p < n && cls(s[p], big) === c) p++;
            while (p < n && cls(s[p], big) === 0) {
                if (s[p] === '\n' && s[p + 1] === '\n') return p + 1;   // empty line
                p++;
            }
            return p;
        }
        function wordEnd(s, p, big) {
            var n = s.length;
            p++;
            while (p < n && cls(s[p], big) === 0) p++;
            var c = cls(s[p], big);
            while (p + 1 < n && cls(s[p + 1], big) === c) p++;
            return Math.min(p, Math.max(0, n - 1));
        }
        function wordBack(s, p, big) {
            if (p > 0) p--;
            while (p > 0 && cls(s[p], big) === 0) p--;
            var c = cls(s[p], big);
            while (p > 0 && cls(s[p - 1], big) === c) p--;
            return p;
        }
        function paraFwd(s, p) {
            var ls = lineStart(s, p);
            while (ls < s.length && lineEnd(s, ls) === ls) ls++;
            while (ls < s.length) {
                var le = lineEnd(s, ls);
                if (le === ls) return ls;
                ls = le + 1;
            }
            return s.length;
        }
        function paraBack(s, p) {
            var ls = lineStart(s, p);
            if (ls === 0) return 0;
            ls = lineStart(s, ls - 1);
            while (ls > 0 && lineEnd(s, ls) === ls) ls = lineStart(s, ls - 1);
            while (ls > 0) {
                if (lineEnd(s, ls) === ls) return ls;
                ls = lineStart(s, ls - 1);
            }
            return 0;
        }
        function findMotion(kind, ch, s, p, n, repeat) {
            var ls = lineStart(s, p), le = lineEnd(s, p), fwd = kind === 'f' || kind === 't', q = p, j;
            if (repeat && kind === 't') q = p + 1;
            if (repeat && kind === 'T') q = p - 1;
            for (var i = 0; i < n; i++) {
                if (fwd) { j = s.indexOf(ch, q + 1); if (j < 0 || j >= le) return null; }
                else { if (q <= ls) return null; j = s.lastIndexOf(ch, q - 1); if (j < ls) return null; }
                q = j;
            }
            if (kind === 't') q--;
            if (kind === 'T') q++;
            return { pos: q, inc: fwd };
        }
        function objWord(s, p, big, around) {
            var ls = lineStart(s, p), le = lineEnd(s, p);
            if (p >= le) return null;
            var c = cls(s[p], big), a = p, b = p + 1;
            while (a > ls && cls(s[a - 1], big) === c) a--;
            while (b < le && cls(s[b], big) === c) b++;
            if (around && c !== 0) {
                var b2 = b;
                while (b2 < le && cls(s[b2], big) === 0) b2++;
                if (b2 > b) b = b2;
                else while (a > ls && cls(s[a - 1], big) === 0) a--;
            }
            return { from: a, to: b };
        }
        function objQuote(s, p, q, around) {
            var ls = lineStart(s, p), le = lineEnd(s, p), idx = [], i;
            for (i = ls; i < le; i++) if (s[i] === q && s[i - 1] !== '\\') idx.push(i);
            for (i = 0; i + 1 < idx.length; i += 2)
                if (p <= idx[i + 1])
                    return around ? { from: idx[i], to: idx[i + 1] + 1 }
                                  : { from: idx[i] + 1, to: idx[i + 1] };
            return null;
        }
        function objBracket(s, p, open, close, around) {
            var d = 0, a = -1, i;
            for (i = Math.min(p, s.length - 1); i >= 0; i--) {
                if (s[i] === close && i !== p) d++;
                else if (s[i] === open) { if (d === 0) { a = i; break; } d--; }
            }
            if (a < 0) return null;
            for (d = 0, i = a + 1; i < s.length; i++) {
                if (s[i] === open) d++;
                else if (s[i] === close) { if (d === 0) break; d--; }
            }
            if (i >= s.length) return null;
            return around ? { from: a, to: i + 1 } : { from: a + 1, to: i };
        }
        function textObject(k, s, p, around) {
            if (k === 'w' || k === 'W') return objWord(s, p, k === 'W', around);
            if (k === '"' || k === "'" || k === '`') return objQuote(s, p, k, around);
            if (PAIRS[k]) return objBracket(s, p, PAIRS[k][0], PAIRS[k][1], around);
            return null;
        }
        // A motion: { pos, lw (linewise), inc (inclusive), vert (keeps goal) }.
        function motion(k, s, p, n, hasCount, op) {
            var ls = lineStart(s, p), le = lineEnd(s, p), q = p, i, d;
            switch (k) {
            case 'h': case 'ArrowLeft': case 'Backspace':
                return { pos: Math.max(ls, p - n) };
            case 'l': case 'ArrowRight': case ' ':
                return { pos: Math.min(op ? le : Math.max(ls, le - 1), p + n) };
            case 'j': case 'ArrowDown':
                return { pos: vmove(s, p, n, V), lw: true, vert: true };
            case 'k': case 'ArrowUp':
                return { pos: vmove(s, p, -n, V), lw: true, vert: true };
            case '+': case 'Enter':
                return { pos: firstNonBlank(s, linesDown(s, p, n)), lw: true };
            case '-':
                for (i = 0; i < n && q > 0; i++) q = lineStart(s, lineStart(s, q) - 1);
                return { pos: firstNonBlank(s, q), lw: true };
            case '0': case 'Home':
                return { pos: ls };
            case '^':
                return { pos: firstNonBlank(s, p) };
            case '$': case 'End':
                V.goal = Infinity;
                return { pos: lineEnd(s, linesDown(s, p, n - 1)), vert: true };
            case 'w': case 'W':
                if (op === 'c' && cls(s[p]) !== 0) return motion(k === 'w' ? 'e' : 'E', s, p, n, hasCount, op);
                for (i = 0; i < n; i++) q = wordFwd(s, q, k === 'W');
                if (op) {   // dw on a line's last word stops at the line end
                    var seg = s.slice(p, q), nl = seg.lastIndexOf('\n');
                    if (nl >= 0 && /^\s*$/.test(seg.slice(nl))) q = p + nl;
                }
                return { pos: q };
            case 'b': case 'B':
                for (i = 0; i < n; i++) q = wordBack(s, q, k === 'B');
                return { pos: q };
            case 'e': case 'E':
                for (i = 0; i < n; i++) q = wordEnd(s, q, k === 'E');
                return { pos: q, inc: true };
            case 'G':
                q = hasCount ? lineAt(s, n) : lineStart(s, s.length);
                return { pos: firstNonBlank(s, q), lw: true };
            case 'gg':
                return { pos: firstNonBlank(s, lineAt(s, hasCount ? n : 1)), lw: true };
            case '}':
                for (i = 0; i < n; i++) q = paraFwd(s, q);
                return { pos: q };
            case '{':
                for (i = 0; i < n; i++) q = paraBack(s, q);
                return { pos: q };
            case ';': case ',':
                if (!V.lastFind) return null;
                d = V.lastFind.kind;
                if (k === ',') d = { f: 'F', F: 'f', t: 'T', T: 't' }[d];
                return findMotion(d, V.lastFind.ch, s, p, n, true);
            case 'n': case 'N':
                if (!V.lastSearch) { message('E35: Kein vorheriger regulärer Ausdruck'); return null; }
                d = V.lastSearch.dir * (k === 'n' ? 1 : -1);
                for (i = 0; i < n; i++) {
                    var j = findText(s, V.lastSearch.t, d > 0 ? q + 1 : q - 1, d);
                    if (j < 0) { message('E486: Muster nicht gefunden: ' + V.lastSearch.t); return null; }
                    q = j;
                }
                return { pos: q };
            case 'C-d': case 'C-u': case 'C-f': case 'C-b':
                d = pageLines();
                if (k === 'C-d' || k === 'C-u') d = Math.max(1, d >> 1);
                if (k === 'C-u' || k === 'C-b') d = -d;
                q = firstNonBlank(s, vmove(s, p, d, { goal: 0 }));
                return { pos: q, lw: true };
            }
            return null;
        }
        function vimOperate(op, from, to, lw) {
            var s = ta.value, text = s.slice(from, to), wasVisual = V.mode !== 'normal';
            var p = ta.selectionStart;
            V.mode = 'normal';
            if (lw) {
                V.reg = { text: text + '\n', lw: true };
                if (op === 'y') { clip(V.reg.text); setCaret(wasVisual ? from : p); return; }
                if (op === 'c') { edit(from, to, ''); vimInsert(from); return; }
                var df = from, dt = to;
                if (dt < s.length) dt++; else if (df > 0) df--;
                edit(df, dt, '');
                var ns = ta.value;
                setCaret(firstNonBlank(ns, Math.min(df, ns.length)));
                return;
            }
            V.reg = { text: text, lw: false };
            if (op === 'y') { clip(text); setCaret(from); return; }
            edit(from, to, '');
            if (op === 'c') { vimInsert(from); return; }
            setCaret(clampN(ta.value, from));
        }
        function vimApply(m, s, p) {
            if (!m) { vimReset(); return; }
            V.keepGoal = !!m.vert;
            if (V.op) {
                var op = V.op, a = Math.min(p, m.pos), b = Math.max(p, m.pos);
                vimReset();
                if (m.lw) vimOperate(op, lineStart(s, a), lineEnd(s, b), true);
                else vimOperate(op, a, Math.min(s.length, b + (m.inc && m.pos >= p ? 1 : 0)), false);
                return;
            }
            vimReset();
            if (V.mode === 'visual' || V.mode === 'vline') { V.cur = clampN(s, m.pos); showVisual(); }
            else setCaret(clampN(s, m.pos));
        }
        function vimPut(after, s, p, n) {
            var r = V.reg;
            if (!r.text) return;
            var t = r.text.repeat(n), at;
            if (r.lw) {
                if (after) {
                    at = lineEnd(s, p);
                    edit(at, at, '\n' + t.slice(0, -1));
                    setCaret(firstNonBlank(ta.value, at + 1));
                } else {
                    at = lineStart(s, p);
                    edit(at, at, t);
                    setCaret(firstNonBlank(ta.value, at));
                }
            } else {
                at = after ? Math.min(p + 1, lineEnd(s, p)) : p;
                edit(at, at, t);
                setCaret(at + t.length - 1);
            }
        }
        function vimJoin(p, n) {
            for (var i = 0; i < Math.max(1, n - 1); i++) {
                var s = ta.value, le = lineEnd(s, p);
                if (le >= s.length) break;
                var j = le + 1;
                while (j < s.length && (s[j] === ' ' || s[j] === '\t')) j++;
                var sep = (j >= s.length || s[j] === '\n' || le === lineStart(s, le) ||
                           s[le - 1] === ' ') ? '' : ' ';
                edit(le, j, sep);
                p = le;
            }
            setCaret(p);
        }
        function vimEx() {
            mbOpen({
                prompt: ':', emptyCancel: true,
                cancel: function () {},
                enter: function (t) {
                    t = t.trim();
                    var s = ta.value;
                    if (t === 'w' || t === 'w!') saveInPlace();
                    else if (/^(wq|x)!?$/.test(t)) save();
                    else if (t === 'q') {
                        if (dirty()) message('E37: Seit der letzten Änderung nicht gespeichert (! zum Erzwingen)');
                        else quit(false);
                    } else if (t === 'q!') quit(true);
                    else if (/^\d+$/.test(t)) setCaret(clampN(s, firstNonBlank(s, lineAt(s, parseInt(t, 10) || 1))));
                    else if (t === '$') setCaret(clampN(s, firstNonBlank(s, lineStart(s, s.length))));
                    else if (t) message('E492: Kein Editor-Befehl: ' + t);
                    reveal(ta.selectionStart);
                }
            });
        }
        function vimSearch(dir, origin) {
            function at(t) { return findText(ta.value, t, dir > 0 ? origin + 1 : origin - 1, dir); }
            mbOpen({
                prompt: dir > 0 ? '/' : '?', emptyCancel: true,
                change: function (t) {
                    var i = at(t);
                    if (i >= 0) { ta.setSelectionRange(i, i + t.length); reveal(i); }
                    else setCaret(origin);
                },
                enter: function (t) {
                    if (!t && V.lastSearch) t = V.lastSearch.t;
                    if (!t) { setCaret(origin); return; }
                    V.lastSearch = { t: t, dir: dir };
                    var i = at(t);
                    if (i < 0) { message('E486: Muster nicht gefunden: ' + t); i = origin; }
                    setCaret(i);
                    reveal(i);
                },
                cancel: function () { setCaret(origin); reveal(origin); }
            });
        }
        function vimNormalCmd(k, s, p) {
            var n = vimCount(), ls = lineStart(s, p), le = lineEnd(s, p), q, i;
            switch (k) {
            case 'd': case 'c': case 'y':
                V.op = k; V.opCount = V.count; V.count = '';
                return true;
            case 'i': vimInsert(p); return true;
            case 'a': vimInsert(Math.min(p + 1, le)); return true;
            case 'I': vimInsert(firstNonBlank(s, p)); return true;
            case 'A': vimInsert(le); return true;
            case 'o': q = indentOf(s, p); edit(le, le, '\n' + q); vimInsert(le + 1 + q.length); return true;
            case 'O': q = indentOf(s, p); edit(ls, ls, q + '\n'); vimInsert(ls + q.length); return true;
            case 'x': case 'Delete': if (p < le) vimOperate('d', p, Math.min(le, p + n), false); return true;
            case 'X': if (p > ls) vimOperate('d', Math.max(ls, p - n), p, false); return true;
            case 'D': vimOperate('d', p, le, false); return true;
            case 'C': vimOperate('c', p, le, false); return true;
            case 's': vimOperate('c', p, Math.min(le, p + n), false); return true;
            case 'S': vimOperate('c', ls, lineEnd(s, linesDown(s, p, n - 1)), true); return true;
            case 'Y': vimOperate('y', ls, lineEnd(s, linesDown(s, p, n - 1)), true); return true;
            case 'p': case 'P': vimPut(k === 'p', s, p, n); return true;
            case 'u': case 'C-r':
                for (i = 0; i < n; i++) hist(k === 'u' ? 'undo' : 'redo');
                setCaret(clampN(ta.value, ta.selectionStart));
                return true;
            case 'J': vimJoin(p, n); return true;
            case '~':
                q = Math.min(le, p + n);
                if (p < le) { edit(p, q, swapCase(s.slice(p, q))); setCaret(clampN(ta.value, q)); }
                return true;
            case 'v': case 'V':
                V.mode = k === 'v' ? 'visual' : 'vline';
                V.anchor = V.cur = p;
                showVisual();
                return true;
            case ':': vimEx(); return true;
            case '/': case '?': vimSearch(k === '/' ? 1 : -1, p); return true;
            }
            return k.length === 1;   // swallow other characters; Tab, PageDown... stay native
        }
        function vimVisualCmd(k, s) {
            var lw = V.mode === 'vline', a = Math.min(V.anchor, V.cur), b = Math.max(V.anchor, V.cur);
            var from = lw ? lineStart(s, a) : a, to = lw ? lineEnd(s, b) : Math.min(s.length, b + 1), t, ins;
            switch (k) {
            case 'v': case 'V':
                t = k === 'v' ? 'visual' : 'vline';
                if (V.mode === t) { V.mode = 'normal'; setCaret(clampN(s, V.cur)); }
                else { V.mode = t; showVisual(); }
                return true;
            case 'o': t = V.anchor; V.anchor = V.cur; V.cur = t; showVisual(); return true;
            case 'd': case 'x': case 'X': case 'Delete': vimOperate('d', from, to, lw); return true;
            case 'y': vimOperate('y', from, to, lw); return true;
            case 'c': case 's': vimOperate('c', from, to, lw); return true;
            case 'p': case 'P':
                t = V.reg;
                ins = t.lw ? (lw ? t.text.slice(0, -1) : '\n' + t.text) : t.text;
                V.reg = { text: s.slice(from, to) + (lw ? '\n' : ''), lw: lw };
                V.mode = 'normal';
                edit(from, to, ins);
                setCaret(clampN(ta.value, from));
                return true;
            case '~': case 'u': case 'U':
                t = s.slice(from, to);
                V.mode = 'normal';
                edit(from, to, k === 'u' ? t.toLowerCase() : k === 'U' ? t.toUpperCase() : swapCase(t));
                setCaret(clampN(ta.value, from));
                return true;
            }
            return k.length === 1;
        }
        function vimDispatch(k, s, p, visual) {
            var pend = V.pending, m;
            if (pend) {
                V.pending = null;
                if (k === 'Escape') { vimReset(); return true; }
                if (pend === 'r') {
                    var n = vimCount(), le = lineEnd(s, p);
                    if (k.length === 1 && p + n <= le) { edit(p, p + n, k.repeat(n)); setCaret(p + n - 1); }
                    vimReset();
                    return true;
                }
                if (pend === 'g') {
                    if (k === 'g') vimApply(motion('gg', s, p, vimCount(), vimHasCount(), V.op), s, p);
                    else vimReset();
                    return true;
                }
                if (pend === 'z') {
                    if (k === 'z' || k === '.') scrollTo(p, 'center');
                    else if (k === 't' || k === 'Enter') scrollTo(p, 'top');
                    else if (k === 'b' || k === '-') scrollTo(p, 'bottom');
                    vimReset();
                    return true;
                }
                if (pend === 'Z') {
                    if (k === 'Z') { if (dirty()) save(); else quit(false); }
                    else if (k === 'Q') quit(true);
                    vimReset();
                    return true;
                }
                if (pend === 'i' || pend === 'a') {
                    var o = textObject(k, s, p, pend === 'a');
                    if (o && V.op) { var op = V.op; vimReset(); vimOperate(op, o.from, o.to, false); }
                    else if (o) { vimReset(); V.anchor = o.from; V.cur = Math.max(o.from, o.to - 1); showVisual(); }
                    else vimReset();
                    return true;
                }
                if (k.length !== 1) { vimReset(); return true; }   // f t F T need a char
                V.lastFind = { kind: pend, ch: k };
                vimApply(findMotion(pend, k, s, p, vimCount(), false), s, p);
                return true;
            }
            if (/^[1-9]$/.test(k) || (k === '0' && V.count)) { V.count += k; return true; }
            if (k === 'Escape') {
                if (visual) { V.mode = 'normal'; setCaret(clampN(s, V.cur)); }
                vimReset();
                return true;
            }
            if (V.op && k === V.op) {           // dd cc yy
                var op2 = V.op, e = linesDown(s, p, vimCount() - 1);
                vimReset();
                vimOperate(op2, lineStart(s, p), lineEnd(s, e), true);
                return true;
            }
            if ((V.op || visual) && (k === 'i' || k === 'a')) { V.pending = k; return true; }
            if ('gftFT'.indexOf(k) >= 0 && k.length === 1 ||
                (!V.op && (k === 'z' || (!visual && (k === 'r' || k === 'Z'))))) {
                V.pending = k;
                return true;
            }
            m = motion(k, s, p, vimCount(), vimHasCount(), V.op);
            if (m) { vimApply(m, s, p); return true; }
            if (k === 'n' || k === 'N' || k === ';' || k === ',') { vimReset(); return true; }
            if (V.op) { vimReset(); return true; }
            var r = visual ? vimVisualCmd(k, s) : vimNormalCmd(k, s, p);
            if (!V.op) V.count = '';
            return r;
        }
        function vimKey(name) {
            if (V.mode === 'insert') {
                if (name !== 'Escape' && name !== 'C-[') return false;
                vimToNormal();
                vimRefresh();
                return true;
            }
            if (/^(M-|s-)/.test(name) || (/^C-/.test(name) && !VCTRL[name])) return false;
            if (name === 'C-[') name = 'Escape';
            var s = ta.value, visual = V.mode !== 'normal';
            var p = visual ? V.cur : ta.selectionStart;
            V.keepGoal = false;
            var handled = vimDispatch(name, s, p, visual);
            if (!V.keepGoal && !V.pending && !V.count) V.goal = null;
            if (handled && !mb) reveal(V.mode === 'visual' || V.mode === 'vline' ? V.cur : point());
            vimRefresh();
            return handled;
        }

        // ---- wiring -------------------------------------------------------
        function refreshMode() {
            if (keymap === 'vim') vimRefresh();
            else {
                ta.classList.remove('vim-normal');
                setMode(keymap === 'emacs' && E.prefix ? 'C-x-' : '');
            }
        }
        function setKeymap(k) {
            keymap = k;
            try { localStorage.setItem(STORE, k); } catch (e) { /* ignore */ }
            mb = null;
            clearTimeout(msgTimer); msgTimer = null;
            E.mark = null; E.prefix = null;
            V.mode = 'normal';
            vimReset();
            if (k === 'vim') setCaret(clampN(ta.value, ta.selectionStart));
            refreshMode();
        }

        ta.addEventListener('keydown', function (ev) {
            if (ev.isComposing || ev.keyCode === 229) return;
            var name = keyName(ev);
            if (!name) return;
            if (mb && mbKey(ev, name)) { ev.preventDefault(); return; }
            if (name === 's-s' || (name === 'C-s' && keymap !== 'emacs')) {
                ev.preventDefault();
                saveInPlace();
                return;
            }
            if (keymap === 'emacs') emacsKey(ev, name);
            else if (keymap === 'vim' && vimKey(name)) ev.preventDefault();
        });
        // Vim normal and visual mode: nothing reaches the text except our
        // own edits (this also stops paste, cut, drop and on-screen keyboards).
        ta.addEventListener('beforeinput', function (ev) {
            if (keymap === 'vim' && V.mode !== 'insert' && !internal) ev.preventDefault();
        });
        ta.addEventListener('input', function () {
            if (internal) return;
            E.mark = null;
            E.lastKill = false;
        });
        ta.addEventListener('mousedown', function () {
            if (mb) { var m = mb; mbClose(); m.cancel(); }
            E.mark = null; E.goal = null; E.lastKill = false;
            V.goal = null;
        });
        // Vim: a mouse selection becomes visual mode; a click leaves it.
        ta.addEventListener('mouseup', function () {
            if (keymap !== 'vim' || V.mode === 'insert') return;
            setTimeout(function () {
                var a = ta.selectionStart, b = ta.selectionEnd;
                vimReset();
                if (a !== b) {
                    var back = ta.selectionDirection === 'backward';
                    if (V.mode === 'normal') V.mode = 'visual';
                    V.anchor = back ? b - 1 : a;
                    V.cur = back ? a : b - 1;
                } else {
                    V.mode = 'normal';
                    setCaret(clampN(ta.value, a));
                }
                vimRefresh();
            }, 0);
        });

        try { keymap = localStorage.getItem(STORE) || 'standard'; } catch (e) { /* ignore */ }
        if (['standard', 'emacs', 'vim'].indexOf(keymap) < 0) keymap = 'standard';
        // A diary entry opened with a fresh time stamp continues at its end.
        if (ta.hasAttribute('data-caret-end')) {
            ta.setSelectionRange(ta.value.length, ta.value.length);
            ta.scrollTop = ta.scrollHeight;
        }
        if (select) {
            select.value = keymap;
            var label = select.closest('label');
            if (label) label.hidden = false;
            select.addEventListener('change', function () { setKeymap(select.value); ta.focus(); });
        }
        setKeymap(keymap);
    }
})();
