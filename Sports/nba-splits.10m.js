#!/usr/bin/env node
// <xbar.title>NBA favorite splits</xbar.title>
// <xbar.version>v1.0</xbar.version>
// <xbar.author>JacobiusMakes</xbar.author>
// <xbar.author.github>JacobiusMakes</xbar.author.github>
// <xbar.desc>Find NBA games where sportsbooks favor opposite teams. Compare both moneylines and the market clocks in a keyless pregame sample from ParlayAPI.</xbar.desc>
// <xbar.image>https://jacobiusmakes.github.io/parlayapi-collections/nba-splits/menu.png</xbar.image>
// <xbar.dependencies>node</xbar.dependencies>
// <xbar.abouturl>https://jacobiusmakes.github.io/parlayapi-collections/nba-splits/</xbar.abouturl>
// Node.js 22+. One public GET per run. No account, API key, dependencies or local storage.
// MIT, Copyright 2026 JacobiusMakes
/* jshint esversion: 11, node: true */
/* global fetch, AbortSignal */
'use strict';

const nbaBoard = (() => {
  const sport = 'basketball_nba';
  const url = 'https://parlay-api.com/v1/try/basketball_nba/odds';
  const guide = 'https://jacobiusmakes.github.io/parlayapi-collections/nba-splits/?from=menu';
  // Feed strings are never copied into menu commands or labels.
  const teams = new Map([
    ['Atlanta Hawks','ATL'], ['Boston Celtics','BOS'], ['Brooklyn Nets','BKN'],
    ['Charlotte Hornets','CHA'], ['Chicago Bulls','CHI'], ['Cleveland Cavaliers','CLE'],
    ['Dallas Mavericks','DAL'], ['Denver Nuggets','DEN'], ['Detroit Pistons','DET'],
    ['Golden State Warriors','GSW'], ['Houston Rockets','HOU'], ['Indiana Pacers','IND'],
    ['Los Angeles Clippers','LAC'], ['LA Clippers','LAC'], ['Los Angeles Lakers','LAL'],
    ['Memphis Grizzlies','MEM'], ['Miami Heat','MIA'], ['Milwaukee Bucks','MIL'],
    ['Minnesota Timberwolves','MIN'], ['New Orleans Pelicans','NOP'], ['New York Knicks','NYK'],
    ['Oklahoma City Thunder','OKC'], ['Orlando Magic','ORL'], ['Philadelphia 76ers','PHI'],
    ['Phoenix Suns','PHX'], ['Portland Trail Blazers','POR'], ['Sacramento Kings','SAC'],
    ['San Antonio Spurs','SAS'], ['Toronto Raptors','TOR'], ['Utah Jazz','UTA'],
    ['Washington Wizards','WAS']
  ]);
  const books = new Map([
    ['bet365','bet365'], ['betmgm','BetMGM'], ['betrivers','BetRivers'], ['caesars','Caesars'],
    ['draftkings','DraftKings'], ['fanatics','Fanatics'], ['fanduel','FanDuel'],
    ['hardrock','Hard Rock Bet'], ['parx','Parx'], ['betonline','BetOnline'], ['bovada','Bovada']
  ]);
  const limit = 600000;
  function clock(s) {
    // Only accept complete UTC timestamps. Date.parse alone normalizes Feb 30.
    if (typeof s !== 'string' || !/^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{1,6})?Z$/.test(s)) return NaN;
    const n = Date.parse(s);
    return Number.isFinite(n) && new Date(n).toISOString().slice(0,19) === s.slice(0,19) ? n : NaN;
  }
  const flags = ('suspended is_suspended inactive locked is_locked removed closed is_closed withdrawn ' +
    'regulation_only draw_no_bet is_alternate is_estimate estimated stale is_stale synthetic is_delayed ' +
    'delayed cancelled canceled completed live in_play is_live is_live_only').split(' ');
  function open(row) {
    return row && typeof row === 'object' && !Array.isArray(row) && (!('sport_key' in row) || row.sport_key === sport) &&
      !flags.some(k => row[k]) &&
      ['active','is_active','is_available','available','is_open','includes_overtime'].every(k => !(k in row) || row[k] === true) &&
      ['period','period_key','line','handicap','point','player','settlement_type','regulation','scope','overtime','market_type','market_scope'].every(k => row[k] == null) &&
      (!('status' in row) || ['scheduled','open','upcoming','pregame','active'].includes(row.status));
  }
  function pair(b, event, now) {
    const fresh = t => now - t >= 0 && now - t <= limit;
    if (!open(b) || !Array.isArray(b.markets)) return null;
    if ('last_update' in b && !fresh(clock(b.last_update))) return null;
    if ('stale_seconds' in b && !(Number.isFinite(b.stale_seconds) && fresh(now - 1000 * b.stale_seconds))) return null;
    const markets = b.markets.filter(m => m && m.key === 'h2h');
    const m = markets[0];
    if (markets.length !== 1 || !open(m) || !fresh(clock(m.last_update)) ||
        !Array.isArray(m.outcomes) || m.outcomes.length !== 2 || !m.outcomes.every(open)) return null;
    const prices = new Map(m.outcomes.map(o => [o.name, o.price]));
    const a = prices.get(event.away_team), h = prices.get(event.home_team);
    if (![a,h].every(v => Number.isInteger(v) && Math.abs(v) >= 100 && Math.abs(v) <= 5000)) return null;
    const profit = v => v > 0 ? v : -10000 / v;
    const side = profit(a) === profit(h) ? 'even' : profit(a) < profit(h) ? 'away' : 'home';
    return {book:books.get(b.key), away:a, home:h, side, updated:clock(m.last_update)};
  }
  function summarize(away, home, rows, start) {
    const counts = {away:0,home:0,even:0};
    for (const row of rows) counts[row.side]++;
    return {away, home, start, rows, counts, split:counts.away > 0 && counts.home > 0};
  }
  function repeated(events, event, away, home, start) {
    return events.some(other => other !== event && (event.id === other.id ||
      (event.canonical_event_id && event.canonical_event_id === other.canonical_event_id) ||
      (teams.get(other.away_team) === away && teams.get(other.home_team) === home &&
       clock(other.commence_time) === start)));
  }
  function board(data, now) {
    if (!open(data) || data.sport_key !== sport || !Array.isArray(data.events) ||
        data.events.length > 5 || data.events_returned !== data.events.length ||
        !Number.isFinite(now) || data.error || !data.events.every(e => e && typeof e === 'object' &&
          !Array.isArray(e) && e.sport_key === sport && typeof e.id === 'string' &&
          /^[a-f0-9]{32}$/.test(e.id) && Array.isArray(e.bookmakers))) throw Error('Invalid NBA response');
    const games = [];
    for (const event of data.events) {
      const away = teams.get(event.away_team), home = teams.get(event.home_team);
      const start = clock(event.commence_time);
      if (!away || !home || away === home || !open(event) || !Number.isFinite(start) || start <= now ||
          event.commence_time_reported !== true) continue;
      if (repeated(data.events, event, away, home, start)) continue;
      const rows = [];
      for (const key of books.keys()) {
        const matches = event.bookmakers.filter(b => b && b.key === key);
        if (matches.length !== 1) continue;
        const row = pair(matches[0],event,now);
        if (row) rows.push(row);
      }
      // A stale disagreement can vanish when newer prices arrive. Keep one short window.
      const latest = Math.max(...rows.map(r => r.updated));
      const near = rows.filter(r => latest - r.updated <= 120000);
      if (near.length >= 2) games.push(summarize(away,home,near,start));
    }
    games.sort((a,b) => Number(b.split)-Number(a.split) || a.start-b.start);
    return {games, now, total:data.events.length};
  }
  async function read() {
    try {
      const res = await fetch(url, {credentials:'omit',referrerPolicy:'no-referrer',redirect:'error',
        cache:'no-store',signal:AbortSignal.timeout(9000)});
      if (res.status === 429) return {error:'Request limit reached. Try later.'};
      if (res.status !== 200) return {error:'NBA sample unavailable.'};
      const data = await res.json();
      return board(data, Date.now());
    } catch (err) {
      return {error:'Could not verify the NBA sample.'};
    }
  }
  const signed = v => (v > 0 ? '+' : '') + v;
  const utc = n => new Date(n).toISOString().slice(5,19).replace('T',' ');
  function menu(result) {
    const lines = [];
    if (result.error) lines.push('NBA ?','---',result.error);
    else {
      const split = result.games.filter(g => g.split).length;
      const header = result.games.length ? split + (split === 1 ? ' split' : ' splits') : '—';
      lines.push('NBA ' + header,'---','Pregame sample · ' + utc(result.now) + ' UTC');
      if (!result.games.length) lines.push(result.total ? 'No games with two eligible books' : 'Sample returned no events');
      for (const g of result.games) {
        const c = g.counts;
        lines.push(g.away + ' at ' + g.home + (g.split ? '  ·  Split' : '  ·  No split'));
        lines.push('--Favor ' + g.away + '  ' + c.away + '     Favor ' + g.home + '  ' + c.home + '     Even  ' + c.even);
        lines.push('--Scheduled ' + utc(g.start) + ' UTC');
        for (const r of g.rows) {
          lines.push('--' + r.book + '    ' + g.away + ' ' + signed(r.away) + '    ' + g.home +
            ' ' + signed(r.home) + '    ·    ' + utc(r.updated) + ' UTC');
        }
      }
    }
    lines.push('---','Method and data · ParlayAPI | href=' + guide);
    return lines.join('\n');
  }
  return {read, board, menu, signed, utc, url};
})();

if (typeof module !== 'undefined' && module.exports) {
  module.exports = nbaBoard;
  if (require.main === module) nbaBoard.read().then(result => console.log(nbaBoard.menu(result)));
}
