#!/usr/bin/env node
/**
 * WoSo.Live — 2027 Women's World Cup Live Results Ingester & Odds Finalizer
 * =========================================================================
 * Fetches live tournament results & schedules from official FIFA API v3,
 * updates quarto_site/data/wwc/wwc_config.json and data/wwc_cache/fifa_intl_supplement.csv,
 * and (with --finalize-odds) evaluates the browser simulator JS engine in Node VM
 * to precompute 10,000 conditioned Monte Carlo odds inside wwc_payload.json.
 *
 * Usage:
 *   node quarto_site/scripts/sync_wwc_results.mjs
 *   node quarto_site/scripts/sync_wwc_results.mjs --skip-intl-supplement
 *   node quarto_site/scripts/sync_wwc_results.mjs --force
 *   node quarto_site/scripts/sync_wwc_results.mjs --finalize-odds
 */

import fs from "node:fs";
import path from "node:path";
import vm from "node:vm";
import { fileURLToPath } from "node:url";

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

// ---------------------------------------------------------------------------
// 1. CLI & PATH RESOLUTION
// ---------------------------------------------------------------------------
const args = process.argv.slice(2);
const hasFlag = (f) => args.includes(f);
const getArg = (prefix, fallback = "") => {
  const hit = args.find((a) => a.startsWith(prefix + "="));
  return hit ? hit.slice(prefix.length + 1) : fallback;
};

function resolveQuartoDir() {
  const explicit = getArg("--quarto-dir");
  if (explicit) return path.resolve(explicit);
  const cands = [
    process.cwd(),
    path.join(process.cwd(), "quarto_site"),
    path.resolve(__dirname, "..")
  ];
  for (const c of cands) {
    if (fs.existsSync(path.join(c, "_quarto.yml"))) return c;
  }
  return path.resolve(__dirname, "..");
}

const QUARTO_DIR = resolveQuartoDir();
const WOSO_ROOT = path.dirname(QUARTO_DIR);
const WWC_DIR = path.resolve(getArg("--out-dir", path.join(QUARTO_DIR, "data", "wwc")));
const CACHE_DIR = path.resolve(getArg("--cache-dir", path.join(WOSO_ROOT, "data", "wwc_cache")));
const CONFIG_PATH = path.join(WWC_DIR, "wwc_config.json");
const PAYLOAD_PATH = path.join(WWC_DIR, "wwc_payload.json");
const QMD_PATH = path.join(QUARTO_DIR, "wwc-simulator.qmd");
const SUPPLEMENT_PATH = path.join(CACHE_DIR, "fifa_intl_supplement.csv");

const FINALIZE_ODDS = hasFlag("--finalize-odds");
const SKIP_INTL = hasFlag("--skip-intl-supplement");
const FORCE_REFRESH = hasFlag("--force");
const ODDS_ITERS = Number(getArg("--iterations", "10000")) || 10000;

const FIFA_BASE = "https://api.fifa.com/api/v3/calendar/matches";
const COMP_WWCQ = "521";
const SEASON_UEFA_PO = "292312";
const SEASON_CONCACAF = "292297";
const SEASON_ICPO = "293198";
const COMP_WWC_FINAL = "103";
const SEASON_WWC_FINAL = "289120";
const COMP_FRIENDLIES_W = "dvtl8sf1262pd2aqgu641qa7u";

const STAGE_UEFA_R1 = "292330";
const STAGE_UEFA_R2 = "292663";
const STAGE_CONCACAF_QF = "292310";
const STAGE_CONCACAF_SF = "292308";
const STAGE_CONCACAF_PI = "292309";
const STAGE_CONCACAF_3RD = "292307";
const STAGE_CONCACAF_FIN = "292306";
const STAGE_ICPO_PRELIM = "293199";

// ---------------------------------------------------------------------------
// 2. CANONICAL TEAM NAME MAPPINGS & ATOMIC IO HELPERS
// ---------------------------------------------------------------------------
const FIFA_TO_DISPLAY = {
  "USA": "United States",
  "Türkiye": "Turkey",
  "Turkiye": "Turkey",
  "Czechia": "Czech Republic",
  "China PR": "China PR",
  "Korea Republic": "South Korea",
  "Korea DPR": "North Korea",
  "DPR Korea": "North Korea",
  "Chinese Taipei": "Chinese Taipei",
  "Côte d'Ivoire": "Ivory Coast",
  "Cote d'Ivoire": "Ivory Coast",
  "Cabo Verde": "Cape Verde",
  "Republic of Ireland": "Republic of Ireland",
  "IR Iran": "Iran",
  "Congo DR": "DR Congo",
  "St Vincent and the Grenadines": "Saint Vincent and the Grenadines",
  "St. Vincent and the Grenadines": "Saint Vincent and the Grenadines",
  "St Kitts and Nevis": "Saint Kitts and Nevis",
  "St. Kitts and Nevis": "Saint Kitts and Nevis",
  "St. Lucia": "Saint Lucia",
  "St Lucia": "Saint Lucia",
  "US Virgin Islands": "United States Virgin Islands",
  "Viet Nam": "Vietnam",
  "Brunei Darussalam": "Brunei",
  "Hong Kong, China": "Hong Kong"
};

const FIFA_TO_MARTJ42 = {
  ...FIFA_TO_DISPLAY,
  "China PR": "China",
  "Korea Republic": "South Korea",
  "Korea DPR": "North Korea",
  "Chinese Taipei": "Taiwan",
  "Kyrgyz Republic": "Kyrgyzstan"
};

const DEFAULT_UEFA_RANKINGS = {
  "England": 1, "Norway": 2, "Netherlands": 3, "Italy": 4, "Republic of Ireland": 5,
  "Sweden": 6, "Iceland": 7, "Austria": 8, "Slovenia": 9,
  "Poland": 10, "Serbia": 11, "Ukraine": 12, "Switzerland": 13, "Scotland": 14,
  "Wales": 15, "Portugal": 16, "Belgium": 17, "Czech Republic": 18,
  "Finland": 19, "Northern Ireland": 20, "Turkey": 21, "Slovakia": 22,
  "Israel": 23, "Albania": 24, "Romania": 25, "Greece": 26, "Belarus": 27,
  "Hungary": 28, "Croatia": 29, "Kosovo": 30, "Lithuania": 31, "Kazakhstan": 32
};

function mapDisplayTeam(rawName) {
  if (!rawName) return null;
  const trimmed = String(rawName).trim();
  if (!trimmed || /^TBD$/i.test(trimmed)) return null;
  return FIFA_TO_DISPLAY[trimmed] || trimmed;
}

function mapMartj42Team(rawName) {
  if (!rawName) return "";
  const trimmed = String(rawName).trim();
  return FIFA_TO_MARTJ42[trimmed] || trimmed;
}

function getFifaTeamName(node) {
  if (!node) return null;
  const arr = node.TeamName;
  if (Array.isArray(arr) && arr.length > 0 && arr[0]?.Description) {
    return arr[0].Description;
  }
  return node.ShortClubName || null;
}

function getFifaDesc(arr, fallback = "") {
  if (Array.isArray(arr) && arr.length > 0 && arr[0]?.Description) {
    return String(arr[0].Description).trim();
  }
  return fallback;
}

function getMatchDateStr(m) {
  const raw = m?.LocalDate || m?.Date || "";
  return String(raw).slice(0, 10);
}

function writeAtomic(targetPath, contentStr) {
  fs.mkdirSync(path.dirname(targetPath), { recursive: true });
  const tmpPath = `${targetPath}.${process.pid}.tmp`;
  fs.writeFileSync(tmpPath, contentStr, "utf8");
  fs.renameSync(tmpPath, targetPath);
}

function writeJsonAtomic(targetPath, obj) {
  const txt = JSON.stringify(obj, null, 2) + "\n";
  JSON.parse(txt); // verify round-trip before rename
  writeAtomic(targetPath, txt);
}

async function fetchJsonWithRetry(url, retries = 3) {
  let lastErr;
  for (let i = 0; i < retries; i++) {
    const ctrl = new AbortController();
    const timer = setTimeout(() => ctrl.abort(), 15000);
    try {
      const resp = await fetch(url, {
        headers: { "User-Agent": "WoSoLive-WWC-Sync/2.0", "Accept": "application/json" },
        signal: ctrl.signal
      });
      clearTimeout(timer);
      if (!resp.ok) throw new Error(`HTTP ${resp.status} ${resp.statusText}`);
      return await resp.json();
    } catch (err) {
      clearTimeout(timer);
      lastErr = err;
      if (i < retries - 1) await new Promise((r) => setTimeout(r, 800 * (i + 1)));
    }
  }
  throw new Error(`FIFA API fetch failed for ${url}: ${lastErr?.message || lastErr}`);
}

async function fetchAllCalendarMatches(paramsObj) {
  const results = [];
  let token = "";
  let page = 0;
  do {
    const qs = new URLSearchParams({ language: "en", count: "500", ...paramsObj });
    if (token) qs.set("ContinuationToken", token);
    const url = `${FIFA_BASE}?${qs.toString()}`;
    const data = await fetchJsonWithRetry(url);
    const batch = Array.isArray(data?.Results) ? data.Results : [];
    results.push(...batch);
    token = data?.ContinuationToken || "";
    page++;
  } while (token && page < 15);
  return results;
}

function parseSingleMatch(m, extra = {}) {
  const homeRaw = getFifaTeamName(m.Home);
  const awayRaw = getFifaTeamName(m.Away);
  const t1 = mapDisplayTeam(homeRaw);
  const t2 = mapDisplayTeam(awayRaw);
  const isFinished = Number(m.MatchStatus) === 0 &&
    m.Home?.Score !== null && m.Home?.Score !== undefined &&
    m.Away?.Score !== null && m.Away?.Score !== undefined;
  const g1 = isFinished ? Number(m.Home.Score) : null;
  const g2 = isFinished ? Number(m.Away.Score) : null;
  const hp = m.HomeTeamPenaltyScore !== null && m.HomeTeamPenaltyScore !== undefined ? Number(m.HomeTeamPenaltyScore) : null;
  const ap = m.AwayTeamPenaltyScore !== null && m.AwayTeamPenaltyScore !== undefined ? Number(m.AwayTeamPenaltyScore) : null;
  const hasPens = hp !== null && ap !== null && hp !== ap;
  let winner = null;
  if (isFinished && t1 && t2) {
    if (g1 > g2) winner = t1;
    else if (g2 > g1) winner = t2;
    else if (hasPens) winner = hp > ap ? t1 : t2;
    else if (m.Winner && String(m.Winner) === String(m.Home?.IdTeam)) winner = t1;
    else if (m.Winner && String(m.Winner) === String(m.Away?.IdTeam)) winner = t2;
  }
  return {
    id_match: String(m.IdMatch || ""),
    match_number: m.MatchNumber !== null && m.MatchNumber !== undefined ? Number(m.MatchNumber) : null,
    date: getMatchDateStr(m),
    t1,
    t2,
    g1,
    g2,
    pens: hasPens,
    pen1: hp,
    pen2: ap,
    winner,
    status: isFinished ? "completed" : "upcoming",
    placeholder_a: m.PlaceHolderA || null,
    placeholder_b: m.PlaceHolderB || null,
    ...extra
  };
}

function pairKey(a, b) {
  return [String(a || ""), String(b || "")].sort().join("\0");
}

// ---------------------------------------------------------------------------
// 3. UEFA PLAY-OFFS BUILDER (521 / 292312)
// ---------------------------------------------------------------------------
function buildTwoLegTie(slotT1, slotT2, legsRaw) {
  const legs = legsRaw.slice().sort((a, b) => String(a.Date || "").localeCompare(String(b.Date || "")));
  const l1Raw = legs[0] || null;
  const l2Raw = legs[1] || null;

  const l1Parsed = l1Raw ? parseSingleMatch(l1Raw) : null;
  const l2Parsed = l2Raw ? parseSingleMatch(l2Raw) : null;

  // Canonical orientation: t1 = Leg 1 home team (or configured slotT1)
  const t1 = l1Parsed?.t1 || slotT1;
  const t2 = l1Parsed?.t2 || slotT2;

  function goalsForPair(legParsed) {
    if (!legParsed || legParsed.status !== "completed") return [null, null];
    if (legParsed.t1 === t1) return [legParsed.g1, legParsed.g2];
    return [legParsed.g2, legParsed.g1];
  }

  function pensForPair(legParsed) {
    if (!legParsed || !legParsed.pens) return [null, null, null];
    if (legParsed.t1 === t1) return [legParsed.pen1, legParsed.pen2, legParsed.winner];
    return [legParsed.pen2, legParsed.pen1, legParsed.winner];
  }

  const [t1L1, t2L1] = goalsForPair(l1Parsed);
  const [t1L2, t2L2] = goalsForPair(l2Parsed);
  const l1Done = l1Parsed?.status === "completed";
  const l2Done = l2Parsed?.status === "completed";

  let status = "upcoming";
  if (l1Done && l2Done) status = "completed";
  else if (l1Done) status = "leg1_complete";

  const g1 = (t1L1 !== null ? t1L1 : 0) + (t1L2 !== null ? t1L2 : 0);
  const g2 = (t2L1 !== null ? t2L1 : 0) + (t2L2 !== null ? t2L2 : 0);
  const [pen1, pen2, penWinner] = pensForPair(l2Parsed);
  const pens = status === "completed" && g1 === g2 && (pen1 !== null || Boolean(l2Parsed?.winner));

  let winner = null;
  let loser = null;
  if (status === "completed") {
    if (g1 > g2) winner = t1;
    else if (g2 > g1) winner = t2;
    else winner = penWinner || l2Parsed?.winner || null;
    if (winner) loser = winner === t1 ? t2 : t1;
  }

  return {
    t1,
    t2,
    status,
    two_legged: true,
    leg1: l1Parsed ? {
      date: l1Parsed.date, home: l1Parsed.t1, away: l1Parsed.t2,
      g1: l1Parsed.g1, g2: l1Parsed.g2, status: l1Parsed.status
    } : null,
    leg2: l2Parsed ? {
      date: l2Parsed.date, home: l2Parsed.t1, away: l2Parsed.t2,
      g1: l2Parsed.g1, g2: l2Parsed.g2, pen1: l2Parsed.pen1, pen2: l2Parsed.pen2, status: l2Parsed.status
    } : null,
    legs1: l1Done || l2Done ? [t1L1, t1L2] : null,
    legs2: l1Done || l2Done ? [t2L1, t2L2] : null,
    g1: status === "completed" ? g1 : (l1Done ? t1L1 : null),
    g2: status === "completed" ? g2 : (l1Done ? t2L1 : null),
    pens: Boolean(pens),
    pen1,
    pen2,
    winner,
    loser
  };
}

function buildUefaConfig(existingUefa, uefaMatches, uefaRankings) {
  const rankMap = {};
  for (const [k, v] of Object.entries(uefaRankings || DEFAULT_UEFA_RANKINGS)) {
    rankMap[k] = Number(v);
  }
  const getRank = (t) => (t && rankMap[t] !== undefined ? Number(rankMap[t]) : 999);

  const r1ByPair = new Map();
  const r2ByPair = new Map();
  for (const m of uefaMatches) {
    const t1 = mapDisplayTeam(getFifaTeamName(m.Home));
    const t2 = mapDisplayTeam(getFifaTeamName(m.Away));
    if (!t1 || !t2) continue;
    const pk = pairKey(t1, t2);
    if (String(m.IdStage) === STAGE_UEFA_R1) {
      if (!r1ByPair.has(pk)) r1ByPair.set(pk, []);
      r1ByPair.get(pk).push(m);
    } else if (String(m.IdStage) === STAGE_UEFA_R2) {
      if (!r2ByPair.has(pk)) r2ByPair.set(pk, []);
      r2ByPair.get(pk).push(m);
    }
  }

  const slotPair = (item) => Array.isArray(item) ? item : [item.t1, item.t2];

  const baseP1 = (existingUefa.r1_path1 || []).map(slotPair);
  const baseP2 = (existingUefa.r1_path2 || []).map(slotPair);
  const r2Pairings = existingUefa.r2_pairings || [[2,2],[7,7],[6,3],[0,1],[3,5],[5,0],[4,4],[1,6]];

  const r1Path1 = baseP1.map(([a, b]) => buildTwoLegTie(a, b, r1ByPair.get(pairKey(a, b)) || []));
  const r1Path2 = baseP2.map(([a, b]) => buildTwoLegTie(a, b, r1ByPair.get(pairKey(a, b)) || []));

  const r2 = r2Pairings.map(([i2, i1]) => {
    const p2Tie = r1Path2[i2];
    const p1Tie = r1Path1[i1];
    const candA = p2Tie?.winner || null;
    const candB = p1Tie?.winner || null;
    const legs = (candA && candB) ? (r2ByPair.get(pairKey(candA, candB)) || []) : [];
    return buildTwoLegTie(candA, candB, legs);
  });

  const allR1Done = [...r1Path1, ...r1Path2].every((t) => t.status === "completed");
  const allR2Done = r2.length === 8 && r2.every((t) => t.status === "completed");
  const anyStarted = [...r1Path1, ...r1Path2, ...r2].some((t) => t.status !== "upcoming");

  const r1Losers = [...r1Path1, ...r1Path2].filter((t) => t.loser).map((t) => t.loser);
  const r2Losers = r2.filter((t) => t.loser).map((t) => t.loser);
  const eliminated = Array.from(new Set([...r1Losers, ...r2Losers]));

  let direct = null;
  let playoff = null;
  if (allR2Done) {
    const sorted = r2.map((t) => t.winner).filter(Boolean).sort((a, b) => getRank(a) - getRank(b));
    direct = sorted.slice(0, 7);
    playoff = sorted[7] || null;
  }

  // Clinched direct: an R2 winner is guaranteed top-7 of 8 if at most 6 other R2 ties could possibly yield a higher-ranked winner
  const clinchedDirect = [];
  if (allR2Done) {
    clinchedDirect.push(...direct);
  } else {
    for (let idx = 0; idx < r2.length; idx++) {
      const tie = r2[idx];
      if (tie.status !== "completed" || !tie.winner) continue;
      const wRank = getRank(tie.winner);
      let maxBetter = 0;
      for (let j = 0; j < r2.length; j++) {
        if (j === idx) continue;
        const other = r2[j];
        if (other.status === "completed") {
          if (other.winner && getRank(other.winner) < wRank) maxBetter++;
        } else {
          const bestPossible = Math.min(getRank(other.t1), getRank(other.t2));
          if (bestPossible < wRank) maxBetter++;
        }
      }
      if (maxBetter <= 6) clinchedDirect.push(tie.winner);
    }
  }

  const status = allR2Done ? "completed" : (anyStarted ? "in_progress" : "upcoming");
  const note = allR2Done
    ? `Settled: ${direct.join(", ")} qualified directly; ${playoff} advances to the Inter-Confederation Play-offs.`
    : allR1Done
      ? "Round 1 completed (16 ties settled). Round 2 two-legged finals run Dec 1 & Dec 5, 2026; top 7 winners by UEFA ranking qualify directly, 8th enters Inter-Confed Play-offs."
      : existingUefa.note;

  return {
    label: existingUefa.label || "UEFA Play-offs",
    window: existingUefa.window || "October-December 2026",
    status,
    r1_completed: allR1Done,
    two_legged: true,
    note,
    direct,
    clinched_direct: clinchedDirect,
    playoff,
    eliminated,
    r1_path1: r1Path1,
    r1_path2: r1Path2,
    r2_pairings: r2Pairings,
    r2
  };
}

// ---------------------------------------------------------------------------
// 4. CONCACAF W CHAMPIONSHIP BUILDER (521 / 292297)
// ---------------------------------------------------------------------------
function buildConcacafConfig(existingCon, conMatches) {
  const byStage = new Map();
  for (const m of conMatches) {
    const st = String(m.IdStage || "");
    if (!byStage.has(st)) byStage.set(st, []);
    byStage.get(st).push(parseSingleMatch(m));
  }

  const qfRaw = byStage.get(STAGE_CONCACAF_QF) || [];
  const sfRaw = byStage.get(STAGE_CONCACAF_SF) || [];
  const piRaw = byStage.get(STAGE_CONCACAF_PI) || [];
  const thirdRaw = byStage.get(STAGE_CONCACAF_3RD) || [];
  const finRaw = byStage.get(STAGE_CONCACAF_FIN) || [];

  const qfSlots = existingCon.qf || [
    ["United States", "El Salvador"],
    ["Canada", "Panama"],
    ["Mexico", "Haiti"],
    ["Jamaica", "Costa Rica"]
  ];
  const slotPair = (item) => Array.isArray(item) ? item : [item.t1, item.t2];

  const qf = qfSlots.map((slot) => {
    const [s1, s2] = slotPair(slot);
    const hit = qfRaw.find((m) => pairKey(m.t1, m.t2) === pairKey(s1, s2));
    return hit || { t1: s1, t2: s2, g1: null, g2: null, pens: false, pen1: null, pen2: null, winner: null, status: "upcoming", date: null };
  });

  const sfPairings = existingCon.sf_pairings || [[0, 3], [1, 2]];
  const piPairings = existingCon.pi_pairings || [[0, 3], [1, 2]];

  const qfWinner = (idx) => (qf[idx]?.status === "completed" ? qf[idx].winner : null);
  const qfLoser = (idx) => {
    const q = qf[idx];
    if (!q || q.status !== "completed" || !q.winner) return null;
    return q.winner === q.t1 ? q.t2 : q.t1;
  };

  function resolvePairMatch(rawList, expectedMn, teamA, teamB) {
    let hit = rawList.find((m) => m.match_number === expectedMn);
    if (!hit && teamA && teamB) {
      hit = rawList.find((m) => pairKey(m.t1, m.t2) === pairKey(teamA, teamB));
    }
    if (!hit) {
      return {
        t1: teamA || null, t2: teamB || null,
        g1: null, g2: null, pens: false, pen1: null, pen2: null, winner: null,
        status: "upcoming", date: null
      };
    }
    return {
      ...hit,
      t1: hit.t1 || teamA || null,
      t2: hit.t2 || teamB || null
    };
  }

  // FIFA match numbers: mn=62 is WQF1(0) vs WQF4(3); mn=61 is WQF2(1) vs WQF3(2)
  const sf = [
    resolvePairMatch(sfRaw, 62, qfWinner(sfPairings[0][0]), qfWinner(sfPairings[0][1])),
    resolvePairMatch(sfRaw, 61, qfWinner(sfPairings[1][0]), qfWinner(sfPairings[1][1]))
  ];

  // FIFA match numbers: mn=63 is LQF1(0) vs LQF4(3); mn=64 is LQF2(1) vs LQF3(2)
  const pi = [
    resolvePairMatch(piRaw, 63, qfLoser(piPairings[0][0]), qfLoser(piPairings[0][1])),
    resolvePairMatch(piRaw, 64, qfLoser(piPairings[1][0]), qfLoser(piPairings[1][1]))
  ];

  const sfWinner = (idx) => (sf[idx]?.status === "completed" ? sf[idx].winner : null);
  const sfLoser = (idx) => (sf[idx]?.status === "completed" && sf[idx].winner ? (sf[idx].winner === sf[idx].t1 ? sf[idx].t2 : sf[idx].t1) : null);

  const finalMatch = resolvePairMatch(finRaw, 66, sfWinner(0), sfWinner(1));
  const thirdPlace = resolvePairMatch(thirdRaw, 65, sfLoser(0), sfLoser(1));

  const direct = qf.filter((m) => m.status === "completed" && m.winner).map((m) => m.winner);
  const playoff = pi.filter((m) => m.status === "completed" && m.winner).map((m) => m.winner);
  const eliminated = pi
    .filter((m) => m.status === "completed" && m.winner)
    .map((m) => (m.winner === m.t1 ? m.t2 : m.t1));

  const allQfDone = qf.every((m) => m.status === "completed");
  const allPiDone = pi.every((m) => m.status === "completed");
  const finDone = finalMatch.status === "completed";
  const allDone = allQfDone && allPiDone && finDone;
  const anyStarted = [...qf, ...sf, ...pi, finalMatch].some((m) => m.status === "completed");

  const status = allDone ? "completed" : (anyStarted ? "in_progress" : "upcoming");
  const note = allDone
    ? `Settled: ${direct.join(", ")} qualified directly; ${playoff.join(", ")} advanced to Inter-Confederation Play-offs; Champion: ${finalMatch.winner}.`
    : allQfDone
      ? `Quarter-Finals completed (${direct.join(", ")} qualified for 2027 WWC). Semi-Finals, Play-Ins & Final conclude Dec 1–5, 2026.`
      : (existingCon.note || "United States receives home-field advantage when active.");

  return {
    label: existingCon.label || "CONCACAF W Championship",
    window: existingCon.window || "November-December 2026",
    status,
    host: existingCon.host || "United States",
    note,
    direct,
    playoff,
    eliminated,
    final_winner: finalMatch.winner || null,
    qf,
    sf_pairings: sfPairings,
    pi_pairings: piPairings,
    sf,
    pi,
    third_place: thirdPlace,
    final: finalMatch
  };
}

// ---------------------------------------------------------------------------
// 5. INTER-CONFEDERATION PLAY-OFFS BUILDER (521 / 293198)
// ---------------------------------------------------------------------------
function computeOfficialPrelimStandings(teams, completedMatches) {
  const map = new Map();
  for (const t of teams) {
    map.set(t, { team: t, played: 0, pts: 0, gd: 0, gs: 0, ga: 0, logs: [] });
  }
  const oppMap = new Map();
  for (const t of teams) oppMap.set(t, []);

  for (const m of completedMatches) {
    if (m.status !== "completed" || !m.t1 || !m.t2) continue;
    const s1 = map.get(m.t1);
    const s2 = map.get(m.t2);
    if (!s1 || !s2) continue;
    s1.played++; s2.played++;
    s1.gs += m.g1; s1.ga += m.g2; s1.gd += (m.g1 - m.g2);
    s2.gs += m.g2; s2.ga += m.g1; s2.gd += (m.g2 - m.g1);
    if (m.g1 > m.g2) s1.pts += 3;
    else if (m.g2 > m.g1) s2.pts += 3;
    else { s1.pts += 1; s2.pts += 1; }
    const log = `${m.t1} ${m.g1} - ${m.g2} ${m.t2} [FINAL]`;
    s1.logs.push(log); s2.logs.push(log);
    oppMap.get(m.t1).push(m.t2);
    oppMap.get(m.t2).push(m.t1);
  }

  function h2hStats(subsetSet) {
    const h2h = new Map();
    for (const t of subsetSet) h2h.set(t, { pts: 0, gd: 0, gs: 0 });
    for (const m of completedMatches) {
      if (m.status !== "completed") continue;
      if (!subsetSet.has(m.t1) || !subsetSet.has(m.t2)) continue;
      const a = h2h.get(m.t1);
      const b = h2h.get(m.t2);
      a.gs += m.g1; a.gd += (m.g1 - m.g2);
      b.gs += m.g2; b.gd += (m.g2 - m.g1);
      if (m.g1 > m.g2) a.pts += 3;
      else if (m.g2 > m.g1) b.pts += 3;
      else { a.pts += 1; b.pts += 1; }
    }
    return h2h;
  }

  const oppSum = (t, field) => (oppMap.get(t) || []).reduce((acc, o) => acc + (map.get(o)?.[field] || 0), 0);

  function sortGroup(arr) {
    if (arr.length <= 1) return arr;
    // Partition by overall points first
    const byPts = new Map();
    for (const r of arr) {
      if (!byPts.has(r.pts)) byPts.set(r.pts, []);
      byPts.get(r.pts).push(r);
    }
    const ptsKeys = Array.from(byPts.keys()).sort((a, b) => b - a);
    const out = [];
    for (const p of ptsKeys) {
      const grp = byPts.get(p);
      if (grp.length === 1) {
        out.push(grp[0]);
        continue;
      }
      const subSet = new Set(grp.map((x) => x.team));
      const h2h = h2hStats(subSet);
      grp.sort((a, b) => {
        const ha = h2h.get(a.team);
        const hb = h2h.get(b.team);
        return (hb.pts - ha.pts) ||
          (hb.gd - ha.gd) ||
          (hb.gs - ha.gs) ||
          (b.gd - a.gd) ||
          (b.gs - a.gs) ||
          (oppSum(b.team, "pts") - oppSum(a.team, "pts")) ||
          (oppSum(b.team, "gd") - oppSum(a.team, "gd")) ||
          (oppSum(b.team, "gs") - oppSum(a.team, "gs")) ||
          a.team.localeCompare(b.team);
      });
      out.push(...grp);
    }
    return out;
  }

  return sortGroup(Array.from(map.values()));
}

function buildIcpoConfig(existingIc, icMatches) {
  const prelimTeams = ["Chinese Taipei", "Uzbekistan", "Ghana", "South Africa", "Papua New Guinea", "Ecuador"];
  const idxOf = new Map(prelimTeams.map((t, i) => [t, i]));

  const prelimRaw = icMatches
    .filter((m) => String(m.IdStage) === STAGE_ICPO_PRELIM)
    .map((m) => parseSingleMatch(m))
    .sort((a, b) => (a.match_number ?? 999) - (b.match_number ?? 999) || String(a.date).localeCompare(String(b.date)));

  const uniqueDates = Array.from(new Set(prelimRaw.map((m) => m.date).filter(Boolean))).sort();
  const mdMap = new Map(uniqueDates.map((d, i) => [d, i + 1]));

  const prelimMatches = prelimRaw.map((m) => ({
    match_number: m.match_number,
    matchday: mdMap.get(m.date) || null,
    date: m.date,
    t1: m.t1,
    t2: m.t2,
    g1: m.g1,
    g2: m.g2,
    status: m.status
  }));

  const prelimSchedule = prelimMatches
    .map((m) => [idxOf.get(m.t1), idxOf.get(m.t2)])
    .filter(([a, b]) => a !== undefined && b !== undefined);

  const completedPrelim = prelimMatches.filter((m) => m.status === "completed");
  const allPrelimDone = prelimMatches.length >= 9 && completedPrelim.length === prelimMatches.length;
  const prelimStatus = allPrelimDone ? "completed" : (completedPrelim.length > 0 ? "in_progress" : "upcoming");
  const prelimStandings = computeOfficialPrelimStandings(prelimTeams, completedPrelim);
  const prelimAdvancers = allPrelimDone ? prelimStandings.slice(0, 2).map((r) => r.team) : null;

  // Phase 2 (Feb 2027) matches when published by FIFA
  const finalRaw = icMatches
    .filter((m) => String(m.IdStage) !== STAGE_ICPO_PRELIM)
    .map((m) => parseSingleMatch(m))
    .sort((a, b) => (a.match_number ?? 999) - (b.match_number ?? 999) || String(a.date).localeCompare(String(b.date)));

  const finalMatches = finalRaw.map((m) => ({
    match_number: m.match_number,
    date: m.date,
    t1: m.t1,
    t2: m.t2,
    g1: m.g1,
    g2: m.g2,
    pens: m.pens,
    pen1: m.pen1,
    pen2: m.pen2,
    winner: m.winner,
    status: m.status
  }));

  const existingFinals = Array.isArray(existingIc.final_matches) ? existingIc.final_matches : [];
  const existingByPair = new Map(existingFinals.map((m) => [pairKey(m.t1, m.t2), m]));

  let effectiveFinals = [];
  if (finalMatches.length > 0) {
    effectiveFinals = finalMatches
      .map((m) => {
        const prev = existingByPair.get(pairKey(m.t1, m.t2));
        return prev ? { ...prev, ...m, path: prev.path ?? m.path, target_group: prev.target_group ?? m.target_group } : m;
      })
      .sort((a, b) => (a.path ?? 99) - (b.path ?? 99));
  } else if (existingFinals.length > 0) {
    effectiveFinals = existingFinals;
  }

  const completedFinals = effectiveFinals.filter((m) => m.status === "completed" && m.winner);
  const allFinalsDone = effectiveFinals.length >= 3 && completedFinals.length === 3;
  const qualifiers = completedFinals.length > 0 ? completedFinals.map((m) => m.winner) : null;
  const eliminatedPrelim = allPrelimDone ? prelimStandings.slice(2).map((r) => r.team) : [];
  const eliminatedFinal = completedFinals.map((m) => (m.winner === m.t1 ? m.t2 : m.t1));

  const status = allFinalsDone ? "completed" : ((completedPrelim.length > 0 || effectiveFinals.length > 0) ? "in_progress" : "upcoming");

  return {
    label: existingIc.label || "Inter-Confederation Play-offs",
    window: existingIc.window || "Nov-Dec 2026 & Feb 2027",
    status,
    prelim_status: prelimStatus,
    host: "Morocco",
    afc: ["Chinese Taipei", "Uzbekistan"],
    conmebol: ["Ecuador", "Venezuela"],
    conmebol_prelim: "Ecuador",
    conmebol_bye: "Venezuela",
    ofc: "Papua New Guinea",
    prelim_teams: prelimTeams,
    prelim_schedule: prelimSchedule.length > 0 ? prelimSchedule : existingIc.prelim_schedule,
    prelim_matches: prelimMatches,
    prelim_standings: prelimStandings,
    prelim_advancers: prelimAdvancers,
    final_matches: effectiveFinals.length > 0 ? effectiveFinals : null,
    qualifiers,
    eliminated: Array.from(new Set([...eliminatedPrelim, ...eliminatedFinal]))
  };
}

// ---------------------------------------------------------------------------
// 6. 2027 WWC FINALS OBSERVER (103 / 289120)
// ---------------------------------------------------------------------------
const DEFAULT_PO_SLOTS = {
  PO1: { path: 1, group: "A", teams: ["Austria", "El Salvador"], label: "PO Path 1 (AUT/SLV)" },
  PO2: { path: 2, group: "D", teams: ["Venezuela", "South Africa"], label: "PO Path 2 (VEN/RSA)" },
  PO3: { path: 3, group: "E", teams: ["Haiti", "Ghana"], label: "PO Path 3 (HAI/GHA)" }
};

function buildWwcFinalConfig(existingFinal, wwcMatches) {
  const extractPoToken = (ph) => {
    const m = String(ph || "").match(/PO\s*([1-3])\b/i);
    return m ? `PO${m[1]}` : null;
  };
  const extractSlotPos = (ph) => {
    const m = String(ph || "").match(/^[A-H]([1-4])\b/i);
    return m ? Number(m[1]) - 1 : -1;
  };

  const parsed = wwcMatches.map((m) => ({
    ...parseSingleMatch(m),
    stage: getFifaDesc(m.StageName),
    group: getFifaDesc(m.GroupName)
  }));
  const hasRealTeams = parsed.some((m) => m.t1 || m.t2);
  if (!hasRealTeams) {
    return existingFinal || {
      status: "upcoming",
      pots: null,
      groups: null,
      knockout_order: [
        ["A1", "B2"], ["C1", "D2"], ["E1", "F2"], ["G1", "H2"],
        ["B1", "A2"], ["D1", "C2"], ["F1", "E2"], ["H1", "G2"]
      ]
    };
  }

  const groupSlots = {};
  const groupMatches = [];
  const knockoutMatches = [];
  for (const m of parsed) {
    if (m.group && /^Group\s+[A-H]$/i.test(m.group)) {
      const gKey = m.group.replace(/^Group\s+/i, "").toUpperCase();
      if (!groupSlots[gKey]) groupSlots[gKey] = [null, null, null, null];
      const slotA = m.t1 || extractPoToken(m.placeholder_a);
      const slotB = m.t2 || extractPoToken(m.placeholder_b);
      const placeSlot = (val, ph) => {
        if (!val) return;
        const pos = extractSlotPos(ph);
        if (pos >= 0 && pos < 4) {
          groupSlots[gKey][pos] = val;
        } else if (!groupSlots[gKey].includes(val)) {
          const emptyIdx = groupSlots[gKey].indexOf(null);
          if (emptyIdx !== -1) groupSlots[gKey][emptyIdx] = val;
        }
      };
      placeSlot(slotA, m.placeholder_a);
      placeSlot(slotB, m.placeholder_b);
      groupMatches.push({ ...m, t1: slotA, t2: slotB });
    } else {
      knockoutMatches.push(m);
    }
  }

  groupMatches.sort((a, b) => (a.match_number ?? 999) - (b.match_number ?? 999));
  knockoutMatches.sort((a, b) => (a.match_number ?? 999) - (b.match_number ?? 999));

  const gOrder = ["A", "B", "C", "D", "E", "F", "G", "H"];
  const allGroupsComplete = gOrder.every((g) => Array.isArray(groupSlots[g]) && groupSlots[g].every(Boolean));
  const groups = allGroupsComplete
    ? Object.fromEntries(gOrder.map((g) => [g, groupSlots[g]]))
    : (existingFinal?.groups || null);

  const hasPoTokens = groups && Object.values(groups).some((arr) => arr.some((t) => /^PO[1-3]$/.test(String(t))));
  const poSlots = existingFinal?.po_slots || (hasPoTokens ? DEFAULT_PO_SLOTS : undefined);

  const anyDone = parsed.some((m) => m.status === "completed");
  const allDone = parsed.length >= 64 && parsed.every((m) => m.status === "completed");
  return {
    ...(existingFinal || {}),
    status: allDone ? "completed" : (anyDone ? "in_progress" : "drawn"),
    pots: existingFinal?.pots ?? null,
    groups,
    ...(poSlots ? { po_slots: poSlots } : {}),
    knockout_order: existingFinal?.knockout_order || [
      ["A1", "B2"], ["C1", "D2"], ["E1", "F2"], ["G1", "H2"],
      ["B1", "A2"], ["D1", "C2"], ["F1", "E2"], ["H1", "G2"]
    ],
    group_matches: groupMatches,
    knockout_matches: knockoutMatches
  };
}

// ---------------------------------------------------------------------------
// 7. INCREMENTAL SENIOR WOMEN'S INTERNATIONAL MATCH SUPPLEMENT
// ---------------------------------------------------------------------------
function csvEscape(v) {
  const s = String(v ?? "");
  return /[",\n\r]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
}

function parseCsvSimple(txt) {
  const lines = txt.split(/\r?\n/).filter((l) => l.trim().length > 0);
  if (lines.length < 2) return [];
  const parseLine = (line) => {
    const out = [];
    let cur = "";
    let inQ = false;
    for (let i = 0; i < line.length; i++) {
      const ch = line[i];
      if (inQ) {
        if (ch === '"' && line[i + 1] === '"') { cur += '"'; i++; }
        else if (ch === '"') inQ = false;
        else cur += ch;
      } else if (ch === '"') {
        inQ = true;
      } else if (ch === ",") {
        out.push(cur); cur = "";
      } else {
        cur += ch;
      }
    }
    out.push(cur);
    return out;
  };
  const headers = parseLine(lines[0]);
  return lines.slice(1).map((l) => {
    const vals = parseLine(l);
    const obj = {};
    headers.forEach((h, idx) => { obj[h] = vals[idx] ?? ""; });
    return obj;
  });
}

function mapFifaTournamentLabel(compNameRaw) {
  const c = String(compNameRaw || "").trim();
  if (/^FIFA Women's World Cup(\u2122)?$/i.test(c)) return "FIFA World Cup";
  if (/Qualif|WC Qualification|Concacaf W Championship|WAFCON|UEFA Women's Euro|Copa Am/i.test(c)) {
    return "FIFA World Cup qualification";
  }
  if (/Olympic/i.test(c)) return "Olympic Games";
  if (/Friendlies Women/i.test(c)) return "Friendly";
  return c || "International Match";
}

function isSeniorWomensNationalMatch(m) {
  if (Number(m?.MatchStatus) !== 0) return false;
  const h = m?.Home || {};
  const a = m?.Away || {};
  if (Number(h.Gender) !== 2 || Number(a.Gender) !== 2) return false;
  if (Number(h.TeamType) !== 1 || Number(a.TeamType) !== 1) return false;
  if (Number(h.AgeType) !== 7 || Number(a.AgeType) !== 7) return false;
  if (h.FootballType !== undefined && Number(h.FootballType) !== 0) return false;
  if (a.FootballType !== undefined && Number(a.FootballType) !== 0) return false;
  if (!h.IdCountry || !a.IdCountry) return false;
  const compName = getFifaDesc(m.CompetitionName);
  if (/hybrid/i.test(compName)) return false;
  if (h.Score === null || h.Score === undefined || a.Score === null || a.Score === undefined) return false;
  return true;
}

async function syncInternationalSupplement(knownCompMatches) {
  const existingRows = (!FORCE_REFRESH && fs.existsSync(SUPPLEMENT_PATH))
    ? parseCsvSimple(fs.readFileSync(SUPPLEMENT_PATH, "utf8"))
    : [];

  const byId = new Map();
  let maxCachedDate = "2026-10-01";
  for (const r of existingRows) {
    if (r.id_match) byId.set(String(r.id_match), r);
    if (r.date && r.date > maxCachedDate) maxCachedDate = r.date;
  }

  // Scan from max("2026-10-01", maxCachedDate - 7 days) up to today
  const dMax = new Date(maxCachedDate + "T00:00:00Z");
  dMax.setUTCDate(dMax.getUTCDate() - 7);
  const floorDate = new Date("2026-10-01T00:00:00Z");
  const startD = dMax > floorDate ? dMax : floorDate;
  const endD = new Date();

  const startIso = startD.toISOString().slice(0, 10);
  const endIso = endD.toISOString().slice(0, 10);

  const collected = [...knownCompMatches];

  // Fetch Women's International Friendlies across the scan window
  const friendlies = await fetchAllCalendarMatches({
    idCompetition: COMP_FRIENDLIES_W,
    from: `${startIso}T00:00:00Z`,
    to: `${endIso}T23:59:59Z`
  });
  collected.push(...friendlies);

  // Also scan 1-day slices with ContinuationToken so no regional tournament/cup is missed
  const cur = new Date(startD.getTime());
  let scannedDays = 0;
  while (cur <= endD) {
    const dayStr = cur.toISOString().slice(0, 10);
    const dayMatches = await fetchAllCalendarMatches({
      from: `${dayStr}T00:00:00Z`,
      to: `${dayStr}T23:59:59Z`
    });
    for (const m of dayMatches) {
      if (isSeniorWomensNationalMatch(m)) collected.push(m);
    }
    cur.setUTCDate(cur.getUTCDate() + 1);
    scannedDays++;
  }

  let addedOrUpdated = 0;
  for (const m of collected) {
    if (!isSeniorWomensNationalMatch(m)) continue;
    const id = String(m.IdMatch || "");
    if (!id) continue;
    const hName = mapMartj42Team(getFifaTeamName(m.Home));
    const aName = mapMartj42Team(getFifaTeamName(m.Away));
    if (!hName || !aName) continue;
    const dateStr = getMatchDateStr(m);
    if (!dateStr || dateStr < "2026-10-01") continue;
    const g1 = Number(m.Home.Score);
    const g2 = Number(m.Away.Score);
    const hp = m.HomeTeamPenaltyScore !== null && m.HomeTeamPenaltyScore !== undefined ? Number(m.HomeTeamPenaltyScore) : null;
    const ap = m.AwayTeamPenaltyScore !== null && m.AwayTeamPenaltyScore !== undefined ? Number(m.AwayTeamPenaltyScore) : null;
    let shootoutWinner = "";
    if (g1 === g2 && hp !== null && ap !== null && hp !== ap) {
      shootoutWinner = hp > ap ? hName : aName;
    }
    const stadiumCountry = m.Stadium?.IdCountry || "";
    const homeCountry = m.Home?.IdCountry || "";
    const neutral = (stadiumCountry && homeCountry && stadiumCountry !== homeCountry) ? "TRUE" : "FALSE";
    const city = getFifaDesc(m.Stadium?.CityName);
    const compDesc = getFifaDesc(m.CompetitionName);

    const row = {
      id_match: id,
      date: dateStr,
      home_team: hName,
      away_team: aName,
      home_score: String(g1),
      away_score: String(g2),
      tournament: mapFifaTournamentLabel(compDesc),
      city,
      country: stadiumCountry,
      neutral,
      shootout_winner: shootoutWinner
    };
    const prev = byId.get(id);
    if (!prev || JSON.stringify(prev) !== JSON.stringify(row)) addedOrUpdated++;
    byId.set(id, row);
  }

  const allRows = Array.from(byId.values()).sort((a, b) => a.date.localeCompare(b.date) || a.id_match.localeCompare(b.id_match));
  const headers = ["id_match", "date", "home_team", "away_team", "home_score", "away_score", "tournament", "city", "country", "neutral", "shootout_winner"];
  const csvOut = [
    headers.join(","),
    ...allRows.map((r) => headers.map((h) => csvEscape(r[h])).join(","))
  ].join("\n") + "\n";

  writeAtomic(SUPPLEMENT_PATH, csvOut);
  return { totalRows: allRows.length, scannedDays, addedOrUpdated };
}

// ---------------------------------------------------------------------------
// 8. CONDITIONED 10K MONTE CARLO FINALIZER (--finalize-odds)
// ---------------------------------------------------------------------------
function extractAppEngineJs(qmdPath) {
  const src = fs.readFileSync(qmdPath, "utf8");
  const m = src.match(/<script\s+id=["']wwc-app-engine["'][^>]*>([\s\S]*?)<\/script>/i);
  if (!m) throw new Error(`Could not locate <script id="wwc-app-engine"> in ${qmdPath}`);
  return m[1];
}

function finalizePrecomputedOdds() {
  if (!fs.existsSync(PAYLOAD_PATH)) throw new Error(`Missing ${PAYLOAD_PATH}`);
  if (!fs.existsSync(CONFIG_PATH)) throw new Error(`Missing ${CONFIG_PATH}`);

  const payload = JSON.parse(fs.readFileSync(PAYLOAD_PATH, "utf8"));
  const cfg = JSON.parse(fs.readFileSync(CONFIG_PATH, "utf8"));
  payload.config = cfg;
  if (cfg.uefa_rankings) payload.uefa_rankings = cfg.uefa_rankings;

  const engineJs = extractAppEngineJs(QMD_PATH);
  const sandbox = {
    globalThis: {},
    Math, Date, performance, Map, Set, Array, Object, Number, String, Boolean, Error, JSON, RegExp, console
  };
  sandbox.globalThis = sandbox;
  vm.runInNewContext(engineJs, sandbox, { filename: "wwc-app-engine.js" });

  const api = sandbox.__WWC_TEST_API__;
  if (!api || typeof api.buildEngineContext !== "function") {
    throw new Error("Failed to extract __WWC_TEST_API__.buildEngineContext from wwc-simulator.qmd");
  }
  const ctx = api.buildEngineContext(payload);

  // Verify every active tournament team resolves in Poisson GLM, WWR, and confederation map
  const activeTeams = new Set([
    ...(cfg.direct_qualifiers?.host || []),
    ...(cfg.direct_qualifiers?.afc || []),
    ...(cfg.direct_qualifiers?.ofc || []),
    ...(cfg.direct_qualifiers?.conmebol || []),
    ...(cfg.direct_qualifiers?.uefa_direct || []),
    ...(cfg.caf?.direct || []),
    ...(cfg.caf?.playoff || []),
    ...(cfg.inter_confed?.afc || []),
    ...(cfg.inter_confed?.conmebol || []),
    cfg.inter_confed?.ofc,
    ...(cfg.uefa?.r1_path1 || []).flatMap((t) => Array.isArray(t) ? t : [t.t1, t.t2]),
    ...(cfg.uefa?.r1_path2 || []).flatMap((t) => Array.isArray(t) ? t : [t.t1, t.t2]),
    ...(cfg.concacaf?.qf || []).flatMap((t) => Array.isArray(t) ? t : [t.t1, t.t2])
  ].filter(Boolean));

  const missingModels = [];
  const unknownConfed = [];
  for (const t of activeTeams) {
    const pair = ctx.getPoissonPair(t, "Brazil", null);
    if (!pair.known) missingModels.push(t);
    if (ctx.getTeamConfed(t) === "UNKNOWN") unknownConfed.push(t);
  }
  if (missingModels.length > 0) {
    throw new Error(`Active tournament teams missing from Poisson GLM: ${missingModels.join(", ")}`);
  }
  if (unknownConfed.length > 0) {
    throw new Error(`Active tournament teams missing confederation mapping: ${unknownConfed.join(", ")}`);
  }

  const mc = ctx.runMonteCarlo(ODDS_ITERS);
  const rows = mc.rows || [];

  const sumQual = rows.reduce((s, r) => s + r.qualPct, 0);
  const sumChamp = rows.reduce((s, r) => s + r.champPct, 0);
  const sumGrp1 = rows.reduce((s, r) => s + r.grp1Pct, 0);
  const sumGrp2 = rows.reduce((s, r) => s + r.grp2Pct, 0);
  if (!(sumQual >= 3199 && sumQual <= 3201)) {
    throw new Error(`Invariant failed: sum(qualPct)=${sumQual.toFixed(2)} (expected ~3200.0)`);
  }
  if (!(sumChamp >= 99.9 && sumChamp <= 100.1)) {
    throw new Error(`Invariant failed: sum(champPct)=${sumChamp.toFixed(2)} (expected ~100.0)`);
  }
  if (!(sumGrp1 >= 799 && sumGrp1 <= 801)) {
    throw new Error(`Invariant failed: sum(grp1Pct)=${sumGrp1.toFixed(2)} (expected ~800.0)`);
  }
  if (!(sumGrp2 >= 799 && sumGrp2 <= 801)) {
    throw new Error(`Invariant failed: sum(grp2Pct)=${sumGrp2.toFixed(2)} (expected ~800.0)`);
  }
  for (const r of rows) {
    for (const k of ["qualPct", "playoffPct", "grp1Pct", "grp2Pct", "r16Pct", "qfPct", "sfPct", "finPct", "champPct"]) {
      if (!Number.isFinite(r[k])) throw new Error(`NaN/Inf detected for ${r.team}.${k}`);
    }
    if (Math.abs((r.grp1Pct + r.grp2Pct) - r.r16Pct) >= 0.01) {
      throw new Error(`Invariant failed for ${r.team}: grp1+grp2=${(r.grp1Pct + r.grp2Pct).toFixed(4)} vs r16=${r.r16Pct.toFixed(4)}`);
    }
  }

  // Assert all settled direct qualifiers hit 100.0%
  const confirmedDirect = [
    ...(cfg.direct_qualifiers?.host || []),
    ...(cfg.direct_qualifiers?.afc || []),
    ...(cfg.direct_qualifiers?.ofc || []),
    ...(cfg.direct_qualifiers?.conmebol || []),
    ...(cfg.direct_qualifiers?.uefa_direct || []),
    ...(cfg.caf?.status === "completed" ? (cfg.caf.direct || []) : []),
    ...(cfg.concacaf?.direct || []),
    ...(cfg.uefa?.direct || cfg.uefa?.clinched_direct || []),
    ...(cfg.inter_confed?.qualifiers || [])
  ];
  const byTeam = new Map(rows.map((r) => [r.team, r]));
  for (const t of confirmedDirect) {
    const rec = byTeam.get(t);
    if (!rec || Math.abs(rec.qualPct - 100) > 1e-6) {
      throw new Error(`Confirmed qualifier ${t} has qualPct=${rec?.qualPct} (expected 100)`);
    }
  }

  // Assert all eliminated teams have 0% qualPct
  const eliminatedAll = [
    ...(cfg.uefa?.eliminated || []),
    ...(cfg.concacaf?.eliminated || []),
    ...(cfg.inter_confed?.eliminated || [])
  ];
  for (const t of eliminatedAll) {
    const rec = byTeam.get(t);
    if (rec && rec.qualPct > 0) {
      throw new Error(`Eliminated team ${t} has qualPct=${rec.qualPct} (expected 0)`);
    }
  }

  payload.precomputed_odds = {
    generated_utc: new Date().toISOString().replace(/\.\d{3}Z$/, "Z"),
    iterations: ODDS_ITERS,
    as_of_label: cfg.as_of_label || "",
    playoff_3slots: rows
      .filter((r) => r.playoffPct > 0)
      .sort((a, b) => b.playoffPct - a.playoffPct)
      .map((r) => ({ team: r.team, prob: Number((r.playoffPct / 100).toFixed(5)) })),
    qual_32slots: rows
      .filter((r) => r.qualPct > 0)
      .sort((a, b) => b.qualPct - a.qualPct)
      .map((r) => ({ team: r.team, prob: Number((r.qualPct / 100).toFixed(5)) })),
    champions: rows
      .filter((r) => r.champPct > 0)
      .sort((a, b) => b.champPct - a.champPct)
      .map((r) => ({ team: r.team, win_prob: Number((r.champPct / 100).toFixed(6)) })),
    conditioned_table: rows.map((r) => ({
      team: r.team,
      confed: r.confed,
      qualPct: Number(r.qualPct.toFixed(3)),
      playoffPct: Number(r.playoffPct.toFixed(3)),
      grp1Pct: Number(r.grp1Pct.toFixed(3)),
      grp2Pct: Number(r.grp2Pct.toFixed(3)),
      r16Pct: Number(r.r16Pct.toFixed(3)),
      qfPct: Number(r.qfPct.toFixed(3)),
      sfPct: Number(r.sfPct.toFixed(3)),
      finPct: Number(r.finPct.toFixed(3)),
      champPct: Number(r.champPct.toFixed(3))
    }))
  };

  writeJsonAtomic(PAYLOAD_PATH, payload);
  console.log(
    `[WWC Finalizer] Verified ${ODDS_ITERS} conditioned sims in ${Math.round(mc.elapsedMs)} ms | ` +
    `confirmed=${confirmedDirect.length}/32 | sumQual=${sumQual.toFixed(1)}% | sumChamp=${sumChamp.toFixed(2)}% | ` +
    `top=${rows[0]?.team} (${rows[0]?.champPct.toFixed(1)}%)`
  );
}

// ---------------------------------------------------------------------------
// 9. MAIN ORCHESTRATOR
// ---------------------------------------------------------------------------
async function syncResults() {
  if (!fs.existsSync(CONFIG_PATH)) {
    throw new Error(`Existing wwc_config.json not found at ${CONFIG_PATH}`);
  }
  const existingCfg = JSON.parse(fs.readFileSync(CONFIG_PATH, "utf8"));
  let existingPayload = null;
  if (fs.existsSync(PAYLOAD_PATH)) {
    try { existingPayload = JSON.parse(fs.readFileSync(PAYLOAD_PATH, "utf8")); } catch { existingPayload = null; }
  }
  const uefaRankings = existingCfg.uefa_rankings || existingPayload?.uefa_rankings || DEFAULT_UEFA_RANKINGS;

  console.log(`[WWC Sync] Fetching FIFA API v3 matches (UEFA ${SEASON_UEFA_PO}, CONCACAF ${SEASON_CONCACAF}, ICPO ${SEASON_ICPO}, WWC ${SEASON_WWC_FINAL})...`);
  const [uefaMatches, conMatches, icMatches, wwcMatches] = await Promise.all([
    fetchAllCalendarMatches({ idCompetition: COMP_WWCQ, idSeason: SEASON_UEFA_PO }),
    fetchAllCalendarMatches({ idCompetition: COMP_WWCQ, idSeason: SEASON_CONCACAF }),
    fetchAllCalendarMatches({ idCompetition: COMP_WWCQ, idSeason: SEASON_ICPO }),
    fetchAllCalendarMatches({ idCompetition: COMP_WWC_FINAL, idSeason: SEASON_WWC_FINAL })
  ]);

  const uefaCfg = buildUefaConfig(existingCfg.uefa || {}, uefaMatches, uefaRankings);
  const concacafCfg = buildConcacafConfig(existingCfg.concacaf || {}, conMatches);
  const icpoCfg = buildIcpoConfig(existingCfg.inter_confed || {}, icMatches);
  const wwcFinalCfg = buildWwcFinalConfig(existingCfg.wwc_final, wwcMatches);

  const dq = existingCfg.direct_qualifiers || {};
  const settledDirect = new Set([
    ...(dq.host || []),
    ...(dq.afc || []),
    ...(dq.ofc || []),
    ...(dq.conmebol || []),
    ...(dq.uefa_direct || []),
    ...(existingCfg.caf?.status === "completed" ? (existingCfg.caf.direct || []) : []),
    ...(concacafCfg.direct || []),
    ...(uefaCfg.direct || uefaCfg.clinched_direct || []),
    ...(icpoCfg.qualifiers || [])
  ]);

  const nowIso = new Date().toISOString().replace(/\.\d{3}Z$/, "Z");
  const todayStr = nowIso.slice(0, 10);

  // Merge updated aliases & AFC/CONMEBOL display spellings safely
  const aliases = {
    ...(existingCfg.aliases || {}),
    "Türkiye": "Turkey",
    "Chinese Taipei": "Taiwan",
    "DPR Korea": "North Korea"
  };

  const confedTeams = {
    ...(existingCfg.confed_teams || {}),
    AFC: Array.from(new Set([...(existingCfg.confed_teams?.AFC || []), "Chinese Taipei", "Taiwan", "Uzbekistan", "DPR Korea"])),
    UEFA_EXTRA: Array.from(new Set([...(existingCfg.confed_teams?.UEFA_EXTRA || []), "Turkey", "Türkiye", "Czechia"]))
  };

  const drawTag = wwcFinalCfg?.status === "drawn" ? " · Groups Drawn" : "";
  const updatedCfg = {
    schema_version: 2,
    tournament_title: existingCfg.tournament_title || "2027 Women's World Cup Simulator",
    as_of_label: `Live Sync · ${todayStr} (${settledDirect.size}/32 Qualified${drawTag})`,
    last_results_sync_utc: nowIso,
    results_source: "FIFA API v3",
    host_team: existingCfg.host_team || "Brazil",
    fallback_lambda: existingCfg.fallback_lambda ?? 1.25,
    fallback_wwr: existingCfg.fallback_wwr ?? 1300,
    aliases,
    ...(existingCfg.fifa_rankings_as_of ? { fifa_rankings_as_of: existingCfg.fifa_rankings_as_of } : {}),
    ...(existingCfg.fifa_rankings ? { fifa_rankings: existingCfg.fifa_rankings } : {}),
    uefa_rankings: uefaRankings,
    confed_teams: confedTeams,
    direct_qualifiers: dq,
    caf: existingCfg.caf,
    uefa: uefaCfg,
    concacaf: concacafCfg,
    inter_confed: icpoCfg,
    draw_rules: existingCfg.draw_rules,
    wwc_final: wwcFinalCfg,
    ...(existingCfg.manual_overrides ? { manual_overrides: existingCfg.manual_overrides } : {})
  };

  const stripSyncTs = (obj) => {
    const copy = { ...obj };
    delete copy.last_results_sync_utc;
    return JSON.stringify(copy);
  };

  if (!FORCE_REFRESH && stripSyncTs(updatedCfg) === stripSyncTs(existingCfg)) {
    console.log("[WWC Sync] No tournament config changes detected; kept existing wwc_config.json.");
  } else {
    writeJsonAtomic(CONFIG_PATH, updatedCfg);
    console.log(
      `[WWC Sync] Config updated: ${settledDirect.size}/32 qualified | ` +
      `UEFA R1=${uefaCfg.r1_completed ? "16/16" : "partial"} R2=${uefaCfg.r2.filter((t) => t.status === "completed").length}/8 | ` +
      `CONCACAF QF=${concacafCfg.qf.filter((m) => m.status === "completed").length}/4 | ` +
      `ICPO Prelim=${icpoCfg.prelim_matches.filter((m) => m.status === "completed").length}/${icpoCfg.prelim_matches.length}`
    );
  }

  if (!SKIP_INTL) {
    const supp = await syncInternationalSupplement([...uefaMatches, ...conMatches, ...icMatches, ...wwcMatches]);
    console.log(
      `[WWC Sync] International supplement saved (${supp.totalRows} rows since 2026-10-01, ` +
      `scanned ${supp.scannedDays} days, updated ${supp.addedOrUpdated} records) -> ${SUPPLEMENT_PATH}`
    );
  }
}

(async () => {
  try {
    if (FINALIZE_ODDS) {
      finalizePrecomputedOdds();
    } else {
      await syncResults();
    }
  } catch (err) {
    console.error(`[WWC Sync ERROR] ${err?.stack || err}`);
    process.exit(1);
  }
})();
