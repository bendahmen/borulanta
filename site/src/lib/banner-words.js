// The words on the match banner, from one fixture of R's banners.json. R computes every figure
// (ADR 0002); this only writes them out: ordinals, W/D/L letters from a result's points, the
// meetings sentence and the top-player lines. Missing values arrive as null.
import { formatDate } from './dates.js';

const DASH = '–';
const DAY_NAMES = { Mon: 'Monday', Tue: 'Tuesday', Wed: 'Wednesday', Thu: 'Thursday', Fri: 'Friday', Sat: 'Saturday', Sun: 'Sunday' };
// More players level than this on man of the match awards and the line says nothing useful.
const MAX_MOM_NAMES = 3;

export function ordinal(n) {
  const teen = n % 100 >= 11 && n % 100 <= 13;
  const suffix = teen ? 'th' : ({ 1: 'st', 2: 'nd', 3: 'rd' }[n % 10] ?? 'th');
  return `${n}${suffix}`;
}

const outcome = (points) => ({ 3: 'W', 1: 'D' }[points] ?? 'L');

const side = ({ team, position, points, form }) => ({
  name: team,
  position: position === null ? DASH : ordinal(position),
  points: points === null ? DASH : String(points),
  form: form.map((result) => outcome(result.points)),
});

// The opponent's initial, for the disc that stands in for a crest they have not got here.
function monogram(name) {
  return name.replace(/^the\s+/i, '').charAt(0).toUpperCase();
}

// Who won and by what, the winner's score first: "they won 3–2", "drew 2–2".
function meetingResult({ goals_for, goals_against, points }) {
  if (points === 1) return `drew ${goals_for}${DASH}${goals_against}`;
  if (points === 3) return `we won ${goals_for}${DASH}${goals_against}`;
  return `they won ${goals_against}${DASH}${goals_for}`;
}

// Meetings arrive newest first.
export function meetingsLine(meetings) {
  if (meetings.length === 0) return 'First meeting';
  const [last] = meetings;
  const when = formatDate(last.date, '%d %b').replace(/^0/, '');
  if (meetings.length === 1) return `Met once: ${when}, ${meetingResult(last)}`;
  return `Met ${meetings.length} times, last on ${when}: ${meetingResult(last)}`;
}

function scorersLine(scorers) {
  if (scorers.length === 0) return null;
  return scorers.map(({ player, goals }) => `${player} ${goals}`).join(', ');
}

// Everyone level at the top shares the one tally.
function momLine(leaders) {
  if (leaders.length === 0 || leaders.length > MAX_MOM_NAMES) return null;
  return `${leaders.map(({ player }) => player).join(', ')} ${leaders[0].mom}`;
}

export function bannerView(file, fixture) {
  const day = DAY_NAMES[formatDate(fixture.date, '%a %d %b %Y').slice(0, 3)];
  return {
    date: fixture.date,
    kickoff: fixture.kickoff || null,
    where: [day, fixture.pitch].filter(Boolean),
    us: side(fixture.us),
    them: side({ ...fixture.them, team: fixture.opponent }),
    monogram: monogram(fixture.opponent),
    meetings: meetingsLine(fixture.meetings),
    scorers: scorersLine(file.top_scorers),
    mom: momLine(file.most_mom),
  };
}
