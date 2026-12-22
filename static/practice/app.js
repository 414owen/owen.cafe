'use strict';
/* Myelinator - jazz guitar exercises in sheet music (no tabs).
   Exercises are generated from chord/scale templates in all 12 keys.
   Pitches are stored as sounding pitches. Guitar sheet music is written
   one octave higher than it sounds, so the renderer adds 12 semitones. */

// --- Music basics ---
var LETTERS = ['C','D','E','F','G','A','B'];
var NATURAL = [0,2,4,5,7,9,11]; // semitones of C D E F G A B
var STRING_OPEN = {1:64, 2:59, 3:55, 4:50, 5:45, 6:40}; // midi, string 1 (high E) to 6 (low E)

function note(letter, acc, octave){ // octave is the sounding octave
  return { l: letter, a: acc, o: octave, m: 12*(octave+1) + NATURAL[letter] + acc };
}
function advance(rootNoteObj, letterSteps, semitones){
  var total = rootNoteObj.l + letterSteps;
  var octShift = Math.floor(total/7);
  var letter = ((total % 7) + 7) % 7;
  var octave = rootNoteObj.o + octShift;
  var midi = rootNoteObj.m + semitones;
  var acc = midi - (12*(octave+1) + NATURAL[letter]);
  return note(letter, acc, octave);
}
function pcOf(n){ return ((n.m % 12) + 12) % 12; }
function accSymbol(acc){
  if (acc === 2) return '##';
  if (acc === 1) return '#';
  if (acc === -1) return 'b';
  if (acc === -2) return 'bb';
  return '';
}
function noteName(n){
  var s = LETTERS[n.l] + accSymbol(n.a);
  return s;
}
function writtenKey(n){ // for the notation renderer: written octave = sounding + 1
  return LETTERS[n.l].toLowerCase() + accSymbol(n.a) + '/' + (n.o + 1);
}
// Pitch (sounding midi) with a given pitch class inside [lo,hi], closest to target.
function pitchForPc(pc, lo, hi, target){
  var best = null, bestDist = 1e9;
  for (var m = lo; m <= hi; m++){
    if (((m % 12) + 12) % 12 === pc){
      var d = Math.abs(m - target);
      if (d < bestDist){ bestDist = d; best = m; }
    }
  }
  if (best === null){ // range holds no note of this pitch class - take the closest one to the target
    for (var m2 = target - 12; m2 <= target + 12; m2++){
      if (((m2 % 12) + 12) % 12 === pc){
        var d2 = Math.abs(m2 - target);
        if (d2 < bestDist){ bestDist = d2; best = m2; }
      }
    }
  }
  return best;
}
// A root note spec for a chromatic root inside a midi range.
var ROOTS = [
  {name:'C',  letter:0, acc:0,  pc:0},
  {name:'C#', letter:0, acc:1,  pc:1},
  {name:'D',  letter:1, acc:0,  pc:2},
  {name:'Eb', letter:2, acc:-1, pc:3},
  {name:'E',  letter:2, acc:0,  pc:4},
  {name:'F',  letter:3, acc:0,  pc:5},
  {name:'F#', letter:3, acc:1,  pc:6},
  {name:'G',  letter:4, acc:0,  pc:7},
  {name:'Ab', letter:5, acc:-1, pc:8},
  {name:'A',  letter:5, acc:0,  pc:9},
  {name:'Bb', letter:6, acc:-1, pc:10},
  {name:'B',  letter:6, acc:0,  pc:11}
];
function rootNote(root, lo, hi, target){
  var midi = pitchForPc(root.pc, lo, hi, target);
  var octave = (midi - NATURAL[root.letter] - root.acc)/12 - 1;
  return note(root.letter, root.acc, octave);
}
function chordRootName(n, suffix){ return noteName(n) + suffix; }

// --- Key signatures ---
// A key signature is stored on an exercise as {name, fifths, accidentals}: name is the
// VexFlow key (the relative major tonic, for example 'Eb'), fifths is the circle-of-fifths
// count (positive sharps, negative flats), and accidentals maps a letter index to the
// accidental the signature puts on that letter in every octave.
var SHARP_ORDER = [3, 0, 4, 1, 5, 2, 6]; // F C G D A E B
var FLAT_ORDER = [6, 2, 5, 1, 4, 0, 3]; // B E A D G C F
var MAJOR_FIFTHS = {
  '0,0': 0, '4,0': 1, '1,0': 2, '5,0': 3, '2,0': 4, '6,0': 5, '3,1': 6, '0,1': 7,
  '3,0': -1, '6,-1': -2, '2,-1': -3, '5,-1': -4, '1,-1': -5, '4,-1': -6, '0,-1': -7
};
function keySignatureFor(rootNoteObj, mode){
  var rel;
  if (mode === 'dorian') rel = advance(rootNoteObj, -1, -2);
  else if (mode === 'phrygian') rel = advance(rootNoteObj, -2, -4);
  else if (mode === 'lydian') rel = advance(rootNoteObj, -3, -5);
  else if (mode === 'mixolydian') rel = advance(rootNoteObj, -4, -7);
  else if (mode === 'locrian') rel = advance(rootNoteObj, 1, 1);
  else if (mode === 'aeolian') rel = advance(rootNoteObj, 2, 3);
  else rel = rootNoteObj; // major
  var fifths = MAJOR_FIFTHS[rel.l + ',' + rel.a];
  if (fifths === undefined) return null;
  var accidentals = {};
  var i;
  if (fifths > 0) for (i = 0; i < fifths; i++) accidentals[SHARP_ORDER[i]] = 1;
  else for (i = 0; i < -fifths; i++) accidentals[FLAT_ORDER[i]] = -1;
  return {name: noteName(rel), fifths: fifths, accidentals: accidentals};
}
function defaultKeySignature(keyRootPc){
  var root = ROOTS[keyRootPc];
  if (!root) return null;
  return keySignatureFor(note(root.letter, root.acc, 4), 'major');
}
// Mode name used for the key signature of a scale or chord quality on a given root.
// A dominant 7 chord takes the Mixolydian signature, a minor chord the natural minor
// signature, and so on, so the notes that belong to the quality sit in the signature
// and only genuinely chromatic notes carry an accidental on the staff.
function qualityKeySignature(rootNoteObj, quality){
  if (quality === 'dom7' || quality === 'bebop') return keySignatureFor(rootNoteObj, 'mixolydian');
  if (quality === 'min' || quality === 'm7' || quality === 'm7b5' || quality === 'dim' || quality === 'dim7' || quality === 'mmaj7' || quality === 'harmonicMinor' || quality === 'jazzMelodicMinor' || quality === 'naturalMinor' || quality === 'minorPentatonic') return keySignatureFor(rootNoteObj, 'aeolian');
  if (quality === 'dorian') return keySignatureFor(rootNoteObj, 'dorian');
  if (quality === 'phrygian') return keySignatureFor(rootNoteObj, 'phrygian');
  if (quality === 'lydian') return keySignatureFor(rootNoteObj, 'lydian');
  if (quality === 'locrian') return keySignatureFor(rootNoteObj, 'locrian');
  return keySignatureFor(rootNoteObj, 'major');
}

// Chord tone tables: [letterSteps, semitones] from the chord root.
var CHORD_TONES = {
  maj7:  [[0,0],[2,4],[4,7],[6,11]],
  dom7:  [[0,0],[2,4],[4,7],[6,10]],
  m7:    [[0,0],[2,3],[4,7],[6,10]],
  m7b5:  [[0,0],[2,3],[4,6],[6,10]],
  dim7:  [[0,0],[2,3],[4,6],[6,9]],
  maj:   [[0,0],[2,4],[4,7]],
  min:   [[0,0],[2,3],[4,7]],
  dim:   [[0,0],[2,3],[4,6]],
  aug:   [[0,0],[2,4],[4,8]]
};
var CHORD_SUFFIX = {maj7:'maj7', dom7:'7', m7:'m7', m7b5:'m7b5', dim7:'dim7', maj:'', min:'m', dim:'dim', aug:'aug'};
var SHELL_TONES = { // root, third, seventh (the 5th is omitted in shell voicings)
  maj7:  [[0,0],[2,4],[6,11]],
  dom7:  [[0,0],[2,4],[6,10]],
  m7:    [[0,0],[2,3],[6,10]],
  m7b5:  [[0,0],[2,3],[6,10]]
};
function tonesOf(rootNoteObj, toneTable){
  return toneTable.map(function(t){ return advance(rootNoteObj, t[0], t[1]); });
}
function rotatedTones(pairs, rotation){
  // Inversion by rotation: wrapped tones move up an octave (7 letter steps, 12 semitones).
  var out = [];
  for (var j = 0; j < pairs.length; j++){
    var src = (j + rotation) % pairs.length;
    var oct = (j + rotation) >= pairs.length ? 1 : 0;
    out.push([pairs[src][0] + oct * 7, pairs[src][1] + oct * 12]);
  }
  return out;
}
function singleEvents(notes, dur){
  return notes.map(function(n){ return {notes:[n], dur: dur}; });
}
function chordEvent(rootNoteObj, toneTable, dur, label, bassString){
  var ev = {notes: tonesOf(rootNoteObj, toneTable), dur: dur, rootL: rootNoteObj.l, rootA: rootNoteObj.a};
  if (label) ev.label = label;
  if (bassString) ev.bassString = bassString;
  return ev;
}

// Scale sequence: one octave up then back down, ending on the tonic.
function scaleSequence(rootNoteObj, semis, letterSteps){
  var count = semis.length;
  var up = [];
  var i;
  for (i = 0; i <= count; i++){
    if (i === count) up.push(advance(rootNoteObj, letterSteps[0] + 7, 12));
    else up.push(advance(rootNoteObj, letterSteps[i], semis[i]));
  }
  var seq = up.slice();
  for (i = count - 1; i >= 0; i--) seq.push(i === 0 ? rootNoteObj : up[i]);
  return seq;
}
function arpeggioSequence(rootNoteObj, tones, withNinth){
  var idx = tones.map(function(_, i){ return i; });
  if (withNinth) idx.push(4);
  function toneAt(i){
    if (i === 4) return advance(rootNoteObj, 8, 14); // 9th: letter step 1 + octave
    var t = tones[i];
    return advance(rootNoteObj, t[0], t[1]);
  }
  var seq = idx.map(toneAt);
  for (var i = idx.length - 2; i >= 0; i--) seq.push(toneAt(idx[i]));
  return seq;
}

// --- Categories ---
// Each category carries a colour, and sister categories share a hue family.
// Green is single-note technique (finger, scales and the notes-per-string
// categories), blue is chord tones played
// as single notes (triads, arpeggios, lines), purple is chord grips played
// together (shell, chords, drop2, strumming), and pink marks exercises defined by their
// source (creators, al-di-meola). Shades inside a family separate the sisters.
// New sits outside the hue families as a pastel red recency tag. It is never
// a primary category, so a newly added exercise keeps its primary category
// and carries New as an extra category instead. Needs Review is the same
// kind of extra category, computed from session dates, so a due exercise
// keeps its primary categories and carries Needs Review on top of them.
var CATEGORIES = [
  {id:'finger',       name:'Finger Exercises',        color:'#8d8',    blurb:'Chromatic patterns, spider crawls, legato and picking drills. Play slowly with a metronome and keep every note even.'},
  {id:'scales',       name:'Scales & Modes',          color:'#6fd3a7', blurb:'Major, Dorian, Mixolydian and natural minor scales, pentatonics and modes in every one-position fingering across the fretboard, patterns in thirds over two octaves, horizontal three-notes-per-string scales and one-string scales, in all 12 keys.'},
  {id:'1-note-per-string', name:'1 Note per String',  color:'#8fe3c0', blurb:'One pinned note on each string in turn before moving to the next string, as in the sweep arpeggio and the shifting CAGED shapes.'},
  {id:'3-notes-per-string', name:'3 Notes per String', color:'#6fdc9b', blurb:'Exactly three notes on each string in turn, shifting on every string change, from the horizontal scales in all twelve keys.'},
  {id:'4-notes-per-string', name:'4 Notes per String', color:'#52c9a5', blurb:'Exactly four notes on each string in turn, from the chromatic crawls and four-finger patterns across every string.'},
  {id:'triads',       name:'Triads',                  color:'#9ccfd8', blurb:'Triad inversions as ascending and descending cascades. Say the note names out loud as you play.'},
  {id:'arpeggios',    name:'Arpeggios',               color:'#99e',    blurb:'Major and minor triad arpeggios first, then seventh-chord arpeggios out to the 9th and back. These are the raw material of jazz lines.'},
  {id:'shell',        name:'Shell Voicings',          color:'#908caa', blurb:'Shell voicings moving through ii-V-I and ii-V-i with a comping rhythm (beat 1, the and of 2, beat 4), plus same-chord exercises that change voicing bar by bar: root on strings 6 and 5, then each inversion.'},
  {id:'chords',       name:'Chords & Voicings',       color:'#c4a7e7', blurb:'Full seventh-chord voicings moving through ii-V-I and ii-V-i with a comping rhythm (beat 1, the and of 2, beat 4), plus same-chord exercises that change grip bar by bar through every inversion.'},
  {id:'drop2',        name:'Drop-2 & Voice Leading',  color:'#a58cff', blurb:'Drop-2 voicings moving through I-ii-V-I and i-ii-V-i. Listen for how smoothly each voice can move.'},
  {id:'strumming',    name:'Strumming Patterns',      color:'#c0a0e0', blurb:'Genre strumming patterns: folk, country boom-chick, pop rock, punk rock, funk, reggae, bossa nova and blues shuffle, two bars per chord plus a whole-note tonic finish.'},
  {id:'lines',        name:'Lines & Licks',           color:'#7f9ff5', blurb:'Chord-tone eighth-note lines over ii-V-I with a chromatic approach note into the tonic. Make each bar sing.'},
  {id:'creators',     name:'Creator Exercises',       color:'#f88',    blurb:'Specific exercises from named guitarists and teachers, each with instructions in the description and a link to the original source.'},
  {id:'al-di-meola',  name:'Al Di Meola',             color:'#eb6f92', blurb:'From A Guide to Chords, Scales, & Arpeggios: the two-octave A major warm-up, chord-family switching for all ten Forms with grips transcribed from the book diagrams, and the Form I arpeggio studies through chord progressions. Other pitches are regenerated from the book sequences and practice procedures.'},
  {id:'new',            name:'New',                     color:'#ffb3ba', blurb:'The most recently added exercises, each also listed under its primary category with the same progress record.'},
  {id:'needs-review',   name:'Needs Review',            color:'#ff9e64', blurb:'Exercises due for review, each also listed under its primary category with the same progress record.'}
];
function catById(id){ for (var i=0;i<CATEGORIES.length;i++){ var cat=CATEGORIES[i]; if (cat && cat.id===id) return cat; } return CATEGORIES[0]; }
// An exercise may belong to several categories at once. cat (the first
// category) stays the primary one used for the stable slug id, so saved
// sessions keep pointing at the same exercise when membership changes.
function catsOf(ex){ var cats = ex.cats && ex.cats.length ? ex.cats : [ex.cat]; return isDueForReview(ex) && cats.indexOf('needs-review') < 0 ? cats.concat('needs-review') : cats; }
function inCategory(ex, catId){ return catsOf(ex).indexOf(catId) >= 0; }
function catNames(ex){ return catsOf(ex).map(function(id){ return catById(id).name; }).join(' + '); }
function tagsHtml(ex){
  return catsOf(ex).map(function(catId){
    var c = catById(catId);
    return '<span class="tag" style="background:' + c.color + '">' + c.name + '</span>';
  }).join(' ');
}

// Chord-form grips transcribed from the book Chord Section diagrams (pages 24-41).
// Each shape is relative to the printed root: [string offset from the root string,
// fret offset from the root fret, letter steps from the root, semitones from the root].
var ADM_FORM_SHAPES = [
  [[-4,-1,11,18],[-3,0,9,15],[-2,-1,6,9],[0,0,0,0]],
  [[-4,2,12,21],[-3,1,9,16],[-2,0,6,10],[0,0,0,0]],
  [[-4,2,12,21],[-3,1,9,16],[-2,0,6,10],[0,1,1,1]],
  [[-4,2,12,21],[-3,1,9,16],[-2,0,6,10],[0,3,1,3]],
  [[-4,0,11,19],[-3,1,9,16],[-2,0,6,10],[0,0,0,0]],
  [[-4,-1,11,18],[-3,1,9,16],[-2,0,6,10],[0,0,0,0]],
  [[-4,0,11,19],[-3,-2,8,13],[-2,0,6,10],[-1,-1,2,4]],
  [[-4,1,11,20],[-3,1,9,16],[-2,0,6,10],[0,0,0,0]],
  [[-4,0,11,19],[-3,0,8,15],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-4,0,11,19],[-3,-1,8,14],[-2,0,6,10],[-1,-1,2,4]],
  [[-4,-1,10,18],[-3,-1,8,14],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,0,9,15],[-2,-1,5,9],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,0,9,15],[-2,0,6,10],[0,0,0,0]],
  [[-4,-1,11,18],[-3,0,9,15],[-2,0,6,10],[0,0,0,0]],
  [[-4,0,11,19],[-3,-1,8,14],[-2,0,6,10],[-1,-2,2,3]],
  [[-4,-2,10,17],[-3,0,9,15],[-2,0,6,10],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,1,9,16],[-2,2,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-4,0,11,19],[-3,1,9,16],[-2,-1,5,9],[0,0,0,0]],
  [[-4,0,11,19],[-3,1,9,16],[-2,1,6,11],[0,0,0,0]],
  [[-4,-1,11,18],[-3,1,9,16],[-2,1,6,11],[0,0,0,0]],
  [[-4,1,11,20],[-3,1,9,16],[-2,1,6,11],[0,0,0,0]],
  [[-4,0,11,19],[-3,-1,8,14],[-2,1,6,11],[-1,-1,2,4],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,0,9,15],[-2,2,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,0,9,15],[-2,1,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-4,0,11,19],[-3,-1,8,14],[-2,-1,5,9],[-1,-1,2,4],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,2,10,17],[-2,0,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-5,0,14,24],[-4,0,11,19],[-3,2,10,17],[-2,0,6,10],[-1,0,3,5],[0,2,1,2]],
  [[-3,1,9,15],[-2,-1,6,9],[-1,1,4,6],[0,0,0,0]],
  [[-4,2,12,21],[-3,2,9,16],[-2,0,6,10],[0,0,0,0]],
  [[-4,2,12,21],[-3,-1,8,13],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-4,2,12,21],[-3,1,8,15],[-2,0,6,10],[0,0,0,0]],
  [[-4,0,11,19],[-3,2,9,16],[-2,0,6,10],[-1,2,4,7],[0,0,0,0],[1,0,-3,-5]],
  [[-3,-2,7,12],[-2,0,6,10],[-1,-1,2,4],[1,-1,-3,-6]],
  [[-3,-1,8,13],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-2,7,12],[-2,0,6,10],[-1,-1,2,4],[1,1,-3,-4]],
  [[-3,1,8,15],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,0,8,14],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-1,10,18],[-3,0,8,14],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,1,9,15],[-2,-1,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-4,0,11,19],[-3,1,9,15],[-2,0,6,10],[-1,2,4,7],[0,0,0,0],[1,0,-3,-5]],
  [[-3,1,9,15],[-2,0,6,10],[-1,1,4,6],[0,0,0,0]],
  [[-3,0,8,14],[-2,0,6,10],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-2,7,12],[-2,0,6,10],[-1,0,3,5],[1,0,-3,-5]],
  [[-4,0,11,19],[-3,2,9,16],[-2,2,7,12],[-1,2,4,7],[0,0,0,0],[1,0,-3,-5]],
  [[-3,2,9,16],[-2,-1,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,1,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,1,6,11],[-1,1,4,6],[0,0,0,0]],
  [[-3,2,9,16],[-2,1,6,11],[-1,3,4,8],[0,0,0,0]],
  [[-3,0,8,14],[-2,1,6,11],[-1,-1,2,4],[0,0,0,0]],
  [[-4,0,11,19],[-3,1,9,15],[-2,2,7,12],[-1,2,4,7],[0,0,0,0],[1,0,-3,-5]],
  [[-4,0,11,19],[-3,1,9,15],[-2,1,6,11],[-1,2,4,7],[0,0,0,0],[1,0,-3,-5]],
  [[-4,0,11,19],[-3,0,8,14],[-2,-1,5,9],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-2,7,12],[-2,0,6,10],[-1,0,3,5],[1,0,-3,-5]],
  [[-4,-2,10,17],[-3,0,8,14],[-2,0,6,10],[0,0,0,0]],
  [[-5,-3,13,21],[-4,-1,11,18],[-3,0,9,15],[0,0,0,0]],
  [[-5,-3,12,21],[-4,-3,9,16],[-3,-3,7,12],[-2,0,6,10],[0,0,0,0]],
  [[-5,-3,12,21],[-4,-3,9,16],[-3,-2,8,13],[-2,0,6,10],[0,0,0,0]],
  [[-5,-3,12,21],[-4,-3,9,16],[-3,0,8,15],[-2,0,6,10],[0,0,0,0]],
  [[-3,-5,6,10],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-3,7,12],[-2,-4,4,6],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,-2,8,13],[-2,0,6,10],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-3,7,12],[-2,-2,4,8],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,0,8,15],[-2,0,6,10],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-1,8,14],[-2,0,6,10],[0,0,0,0]],
  [[-4,-1,10,18],[-3,-1,8,14],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-6,5,9],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-5,6,10],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-5,6,10],[-2,-4,4,6],[-1,-2,2,3],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-5,6,10],[-2,-3,4,7],[-1,-2,2,3]],
  [[-4,-2,10,17],[-3,-3,7,12],[-2,0,6,10],[0,0,0,0]],
  [[-3,-3,7,12],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-6,5,9],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-4,6,11],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-4,6,11],[-2,-4,4,6],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-4,6,11],[-2,-2,4,8],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-4,6,11],[-2,-3,4,7],[-1,-1,2,4]],
  [[-3,-3,7,12],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-4,6,11],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-3,7,12],[-2,-1,5,9],[-1,-1,2,4]],
  [[-4,-2,10,17],[-3,-3,7,12],[-2,0,6,10],[0,0,0,0]],
  [[-4,-2,10,17],[-3,-1,8,14],[-2,0,6,10],[0,0,0,0]],
  [[-3,-5,6,9],[-2,-4,4,6],[-1,-2,2,3],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-2,7,12],[-2,-1,5,9],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,-1,8,13],[-2,-1,5,9],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,1,8,15],[-2,-1,5,9],[0,-2,-1,-2]],
  [[-3,-4,6,10],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-2,7,12],[-2,-4,4,6],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,-1,8,13],[-2,0,6,10],[0,0,0,0]],
  [[-4,-3,9,16],[-3,-2,7,12],[-2,-2,4,8],[0,-2,-1,-2]],
  [[-4,-3,9,16],[-3,1,8,15],[-2,0,6,10],[0,0,0,0]],
  [[-4,-3,9,16],[-3,0,8,14],[-2,0,6,10],[0,0,0,0]],
  [[-4,-1,10,18],[-3,-2,7,12],[-2,0,6,10],[-1,-3,1,2]],
  [[-3,-5,5,9],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-4,6,10],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-4,6,10],[-2,-4,4,6],[-1,-2,2,3],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-4,6,10],[-2,-3,4,7],[-1,-2,2,3]],
  [[-4,-2,10,17],[-3,-2,7,12],[-2,0,6,10],[0,0,0,0]],
  [[-3,-2,7,12],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-5,5,9],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-4,4,6],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-2,4,8],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-3,6,11],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-2,7,12],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-3,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-4,-5,8,14],[-3,-5,5,9],[-2,-3,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-4,-2,10,17],[-3,-2,7,12],[-2,0,6,10],[0,0,0,0]],
  [[-4,-2,10,17],[-3,-2,7,12],[-2,0,6,10],[-1,-3,1,2]],
  [[-2,0,6,9],[-1,1,4,6],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,1,1,1],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,3,1,3],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,1,4,6],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,1,1,1],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,8],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,3,1,3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,2,1,2],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,2,1,2],[2,4,-4,-6]],
  [[-2,0,5,9],[-1,2,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,1,4,6],[0,0,0,0],[2,1,-5,-9]],
  [[-3,0,8,14],[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[2,3,-4,-7]],
  [[-2,3,7,12],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,0,5,9],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,1,4,6],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,3,4,8],[0,0,0,0],[2,2,-5,-8]],
  [[-3,0,8,14],[-2,2,6,11],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,3,7,12],[-1,2,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,2,6,11],[-1,2,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-3,0,8,14],[-2,0,5,9],[-1,2,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,7],[0,0,0,0],[2,3,-4,-7]],
  [[-2,1,6,10],[-1,2,4,7],[0,2,1,2],[2,3,-4,-7]],
  [[-2,3,7,12],[-1,5,6,9],[0,3,2,3],[2,4,-3,-6]],
  [[-2,1,6,10],[-1,3,4,7],[0,0,0,0],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,1,1,1],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,3,1,3],[1,2,-2,-3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,2,4,6],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,1,1,1],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,4,4,8],[0,0,0,0],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,3,1,3],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,2,1,2],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,2,1,2],[2,4,-4,-6]],
  [[-2,0,5,9],[-1,3,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,3,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,2,4,6],[0,0,0,0],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,3,4,7],[0,2,1,2],[2,1,-5,-9]],
  [[-2,1,6,10],[-1,3,4,7],[0,0,0,0],[2,3,-4,-7]],
  [[-2,3,7,12],[-1,3,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,0,5,9],[-1,3,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,3,4,7],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,2,4,6],[0,0,0,0],[2,2,-5,-8]],
  [[-2,2,6,11],[-1,4,4,8],[0,0,0,0],[2,2,-5,-8]],
  [[-2,7,9,16],[-1,8,7,12],[0,7,4,7],[1,7,1,2],[2,10,0,0],[3,7,-5,-8]],
  [[-2,3,7,12],[-1,3,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,2,6,11],[-1,3,4,7],[0,0,0,0],[2,1,-5,-9]],
  [[-2,0,5,9],[-1,3,4,7],[0,2,1,2],[2,2,-5,-8]],
  [[-2,1,6,10],[-1,3,4,7],[0,0,0,0],[2,3,-4,-7]],
  [[-2,1,6,10],[-1,3,4,7],[0,2,1,2],[2,3,-4,-7]],
  [[-3,0,9,15],[-2,-1,6,9],[-1,1,4,6],[0,0,0,0]],
  [[-3,1,9,16],[-2,0,6,10],[-1,4,5,9],[0,0,0,0]],
  [[-3,1,9,16],[-2,0,6,10],[-1,4,5,9],[0,1,1,1]],
  [[-3,1,9,16],[-2,0,6,10],[-1,4,5,9],[0,3,1,3]],
  [[-3,1,9,16],[-2,0,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,16],[-2,0,6,10],[-1,1,4,6],[0,0,0,0]],
  [[-3,-2,8,13],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,1,9,16],[-2,0,6,10],[-1,3,4,8],[0,0,0,0]],
  [[-3,0,8,15],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-1,8,14],[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-3,3,10,18],[-2,0,6,10],[-1,2,4,7],[0,2,1,2]],
  [[-3,0,9,15],[-2,-1,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-3,0,9,15],[-2,0,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,0,9,15],[-2,0,6,10],[-1,1,4,6],[0,0,0,0]],
  [[-3,-1,8,14],[-2,0,6,10],[-1,-2,2,3],[0,0,0,0]],
  [[-3,2,10,17],[-2,0,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,16],[-2,2,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,16],[-2,-1,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,16],[-2,1,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,16],[-2,1,6,11],[-1,1,4,6],[0,0,0,0]],
  [[-3,1,9,16],[-2,1,6,11],[-1,3,4,8],[0,0,0,0]],
  [[-3,-1,8,14],[-2,1,6,11],[-1,-1,2,4],[0,0,0,0]],
  [[-3,0,9,15],[-2,2,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-3,0,9,15],[-2,1,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-3,-1,8,14],[-2,-1,5,9],[-1,-1,2,4],[0,0,0,0]],
  [[-3,2,10,17],[-2,0,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,10,17],[-2,0,6,10],[-1,2,4,7],[0,2,1,2]],
  [[-2,-1,6,9],[-1,-2,2,3],[0,0,0,0],[1,-1,-3,-6]],
  [[-2,0,6,10],[-1,-1,2,4],[0,0,0,0],[1,2,-2,-3]],
  [[-2,0,6,10],[-1,-1,2,4],[0,1,1,1],[1,2,-2,-3]],
  [[-2,0,6,10],[-1,-1,2,4],[0,3,1,3],[1,2,-2,-3]],
  [[-2,0,6,10],[-1,-1,2,4],[0,0,0,0]],
  [[-2,0,6,10],[-1,-1,2,4],[0,0,0,0],[1,-1,-3,-6]],
  [[-2,0,6,10],[-1,-1,2,4],[0,1,1,1],[1,0,-3,-5]],
  [[-2,0,6,10],[-1,-1,2,4],[0,0,0,0],[1,1,-3,-4]],
  [[-2,0,6,10],[-1,-1,2,4],[0,3,1,3],[1,0,-3,-5]],
  [[-2,0,6,10],[-1,-1,2,4],[0,2,1,2],[1,0,-3,-5]],
  [[-3,0,8,14],[-2,0,6,10],[-1,1,3,6],[0,0,0,0]],
  [[-2,-1,5,9],[-1,-2,2,3],[0,0,0,0]],
  [[-2,0,6,10],[-1,-2,2,3],[0,0,0,0]],
  [[-2,0,6,10],[-1,-2,2,3],[0,0,0,0],[1,-1,-3,-6]],
  [[-2,0,6,10],[-1,-2,2,3],[0,2,1,2],[1,0,-3,-5]],
  [[-2,0,6,10],[-1,0,3,5],[0,0,0,0],[1,0,-3,-5]],
  [[-2,2,7,12],[-1,-1,2,4],[0,0,0,0]],
  [[-2,-1,5,9],[-1,-1,2,4],[0,0,0,0]],
  [[-2,1,6,11],[-1,-1,2,4],[0,0,0,0]],
  [[-2,1,6,11],[-1,-1,2,4],[0,0,0,0],[1,-1,-3,-6]],
  [[-2,1,6,11],[-1,-1,2,4],[0,0,0,0],[1,1,-3,-4]],
  [[-2,1,6,11],[-1,-1,2,4],[0,2,1,2],[1,0,-3,-5]],
  [[-2,2,7,12],[-1,-2,2,3],[0,0,0,0]],
  [[-2,1,6,11],[-1,-2,2,3],[0,0,0,0]],
  [[-2,-1,5,9],[-1,-1,2,4],[0,2,1,2],[1,0,-3,-5]],
  [[-2,0,6,10],[-1,0,3,5],[0,0,0,0],[1,0,-3,-5]],
  [[-3,0,8,14],[-2,0,6,10],[-1,0,3,5],[0,0,0,0]],
  [[-3,1,9,15],[-2,0,6,9],[-1,1,4,6],[0,0,0,0]],
  [[-3,-2,7,12],[-2,0,5,9],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,-1,8,13],[-2,0,5,9],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,1,8,15],[-2,-2,4,7],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,-4,6,10],[-2,-2,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-2,7,12],[-2,-3,4,6],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,-1,8,13],[-2,-2,4,7],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,-2,7,12],[-2,-1,4,8],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,1,8,15],[-2,-2,4,7],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,-1,2,4],[0,-2,-1,-2]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,1,3,6],[0,-2,-1,-2]],
  [[-3,-5,5,9],[-2,-2,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-4,6,10],[-2,-2,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-4,6,10],[-2,-3,4,6],[-1,-2,2,3],[0,0,0,0]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,-2,2,3],[0,-2,-1,-2]],
  [[-3,-2,7,12],[-2,-2,4,7],[-1,0,3,5],[0,-2,-1,-2]],
  [[-3,-2,7,12],[-2,-2,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-5,5,9],[-2,-2,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-2,4,7],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-3,4,6],[-1,-1,2,4],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-1,4,8],[-1,-1,2,4],[0,0,0,0]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,-1,2,4],[0,-1,-1,-1]],
  [[-3,-2,7,12],[-2,-2,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,-3,6,11],[-2,-2,4,7],[-1,-2,2,3],[0,0,0,0]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,-1,2,4],[0,-3,-2,-3]],
  [[-3,-2,7,12],[-2,-2,4,7],[-1,0,3,5],[0,-2,-1,-2]],
  [[-3,0,8,14],[-2,-2,4,7],[-1,0,3,5],[0,-2,-1,-2]],
  [[-2,3,7,12],[-1,4,6,9],[0,6,4,6]],
  [[-3,2,9,16],[-2,1,6,10],[-1,2,4,7],[1,2,-2,-3]],
  [[-3,2,9,16],[-2,1,6,10],[-1,2,4,7],[0,1,1,1],[1,2,-2,-3]],
  [[-3,2,9,16],[-2,1,6,10],[-1,2,4,7],[0,3,1,3],[1,2,-2,-3]],
  [[-3,2,9,16],[-2,1,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,1,6,10],[-1,1,4,6],[0,0,0,0]],
  [[-2,1,6,10],[-1,2,4,7],[0,4,2,4]],
  [[-3,2,9,16],[-2,1,6,10],[-1,3,4,8],[0,0,0,0]],
  [[-3,1,8,15],[-2,1,6,10],[-1,2,4,7],[0,4,2,4]],
  [[-3,0,8,14],[-2,1,6,10],[-1,2,4,7],[0,4,2,4]],
  [[-3,4,10,18],[-2,1,6,10],[-1,2,4,7],[0,2,1,2]],
  [[-3,1,9,15],[-2,0,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,15],[-2,1,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,15],[-2,1,6,10],[-1,1,4,6],[0,0,0,0]],
  [[-3,0,8,14],[-2,1,6,10],[-1,2,4,7],[0,3,2,3]],
  [[-3,3,10,17],[-2,1,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,3,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,0,5,9],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,2,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-3,2,9,16],[-2,2,6,11],[-1,1,4,6],[0,0,0,0]],
  [[-3,2,9,16],[-2,2,6,11],[-1,3,4,8],[0,0,0,0]],
  [[-3,0,8,14],[-2,2,6,11],[-1,2,4,7],[0,4,2,4]],
  [[-3,1,9,15],[-2,3,7,12],[-1,2,4,7],[0,0,0,0]],
  [[-3,1,9,15],[-2,2,6,11],[-1,2,4,7],[0,0,0,0]],
  [[-3,0,8,14],[-2,0,5,9],[-1,2,4,7],[0,4,2,4]],
  [[-3,3,10,17],[-2,1,6,10],[-1,2,4,7],[0,0,0,0]],
  [[-3,3,10,17],[-2,1,6,10],[-1,2,4,7],[0,2,1,2]],
];
var ADM_FORM_GRIPS = {
  'I': {dim7:0,dom13:1,dom13b9:2,dom13s9:3,dom7:4,dom7b5:5,dom7b9:6,dom7s5:7,dom7s9:8,dom9:9,dom9s11:10,m6:11,m7:12,m7b5:13,m9:14,m11:15,maj:16,maj6:17,maj7:18,maj7b5:19,maj7s5:20,maj9:21,min:22,mmaj7:23,sixNine:24,sus4dom7:25,sus4dom9:26},
  'II': {dim7:27,dom13:28,dom13b9:29,dom13s9:30,dom7:31,dom7b5:32,dom7b9:33,dom7s5:34,dom7s9:35,dom9:36,dom9s11:37,m6:38,m7:39,m7b5:40,m9:41,m11:42,maj:43,maj6:44,maj7:45,maj7b5:46,maj7s5:47,maj9:48,min:49,mmaj7:50,sixNine:51,sus4dom7:52,sus4dom9:53},
  'III': {dim7:54,dom13:55,dom13b9:56,dom13s9:57,dom7:58,dom7b5:59,dom7b9:60,dom7s5:61,dom7s9:62,dom9:63,dom9s11:64,m6:65,m7:66,m7b5:67,m9:68,m11:69,maj:70,maj6:71,maj7:72,maj7b5:73,maj7s5:74,maj9:75,min:76,mmaj7:77,sixNine:78,sus4dom7:79,sus4dom9:80},
  'IV': {dim7:81,dom13:82,dom13b9:83,dom13s9:84,dom7:85,dom7b5:86,dom7b9:87,dom7s5:88,dom7s9:89,dom9:90,dom9s11:91,m6:92,m7:93,m7b5:94,m9:95,m11:96,maj:97,maj6:98,maj7:99,maj7b5:100,maj7s5:101,maj9:102,min:103,mmaj7:104,sixNine:105,sus4dom7:106,sus4dom9:107},
  'V': {dim7:108,dom13:109,dom13b9:110,dom13s9:111,dom7:112,dom7b5:113,dom7b9:114,dom7s5:115,dom7s9:116,dom9:117,dom9s11:118,m6:119,m7:120,m7b5:121,m9:122,m11:123,maj:124,maj6:125,maj7:126,maj7b5:127,maj7s5:128,maj9:129,min:130,mmaj7:131,sixNine:132,sus4dom7:133,sus4dom9:134},
  'VI': {dim7:135,dom13:136,dom13b9:137,dom13s9:138,dom7:139,dom7b5:140,dom7b9:141,dom7s5:142,dom7s9:143,dom9:144,dom9s11:145,m6:146,m7:147,m7b5:148,m9:149,m11:150,maj:151,maj6:152,maj7:153,maj7b5:154,maj7s5:155,maj9:156,min:157,mmaj7:158,sixNine:159,sus4dom7:160,sus4dom9:161},
  'VII': {dim7:162,dom13:163,dom13b9:164,dom13s9:165,dom7:166,dom7b5:167,dom7b9:168,dom7s5:169,dom7s9:170,dom9:171,dom9s11:172,m6:173,m7:174,m7b5:175,m9:176,m11:177,maj:178,maj6:179,maj7:180,maj7b5:181,maj7s5:182,maj9:183,min:184,mmaj7:185,sixNine:186,sus4dom7:187,sus4dom9:188},
  'VIII': {dim7:189,dom13:190,dom13b9:191,dom13s9:192,dom7:193,dom7b5:194,dom7b9:195,dom7s5:196,dom7s9:197,dom9:198,dom9s11:199,m6:200,m7:201,m7b5:202,m9:203,m11:204,maj:205,maj6:206,maj7:207,maj7b5:208,maj7s5:209,maj9:210,min:211,mmaj7:212,sixNine:213,sus4dom7:214,sus4dom9:215},
  'IX': {dim7:216,dom13:217,dom13b9:218,dom13s9:219,dom7:220,dom7b5:221,dom7b9:222,dom7s5:223,dom7s9:224,dom9:225,dom9s11:226,m6:227,m7:228,m7b5:229,m9:230,m11:231,maj:232,maj6:233,maj7:234,maj7b5:235,maj7s5:236,maj9:237,min:238,mmaj7:239,sixNine:240,sus4dom7:241,sus4dom9:242},
  'X': {dim7:243,dom13:244,dom13b9:245,dom13s9:246,dom7:247,dom7b5:248,dom7b9:249,dom7s5:250,dom7s9:251,dom9:252,dom9s11:253,m6:254,m7:255,m7b5:256,m9:257,m11:258,maj:259,maj6:260,maj7:261,maj7b5:262,maj7s5:263,maj9:264,min:265,mmaj7:266,sixNine:267,sus4dom7:268,sus4dom9:269},
};
var ADM_FORM_ROOTS = {'III':'B', 'II':'C', 'IV':'E', 'IX':'Ab', 'I':'G', 'VIII':'C', 'VII':'G', 'VI':'Bb', 'V':'F', 'X':'Eb'};
var ADM_FORM_ROOTPOS = {'I':[6,2], 'II':[5,2], 'III':[6,6], 'IV':[5,6], 'V':[4,2], 'VI':[3,2], 'VII':[6,2], 'VIII':[5,2], 'IX':[4,5], 'X':[4,0]};
// --- Exercise builders ---
var EXERCISES = [];
function slugify(s){
  return s.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-+|-+$/g, '');
}
function addExercise(cat, title, subtitle, desc, targetBpm, events, keyRoot, criteria, source, extraCats, keySig){
  // Stable slug IDs: positional IDs renumber every later exercise when a
  // builder is inserted, removed, or reordered, silently corrupting saved
  // sessions. A slug only breaks if this exercise itself is renamed.
  var baseId = cat + '-' + slugify(title);
  var id = baseId, suffix = 2;
  while (EXERCISES.some(function(e){ return e.id === id; })){ id = baseId + '-' + suffix; suffix++; }
  var cats = [cat];
  (extraCats || []).forEach(function(c){ if (cats.indexOf(c) < 0) cats.push(c); });
  // Key signature: an explicit object or null wins. When omitted, an exercise with a
  // key root defaults to that major key, and a keyless (chromatic or mixed key) exercise
  // gets no signature and keeps its printed accidentals.
  var signature = keySig;
  if (signature === undefined) signature = keyRoot === null ? null : defaultKeySignature(keyRoot);
  EXERCISES.push({
    id: id,
    cat: cat, cats: cats, title: title, subtitle: subtitle, desc: desc,
    targetBpm: targetBpm, events: events,
    keyRoot: (keyRoot === undefined ? null : keyRoot),
    keySignature: signature,
    criteria: criteria || '',
    source: source || null
  });
}
function sourceHtml(ex){
  if (!ex.source) return '';
  return '<a href="' + esc(ex.source.url) + '" target="_blank" rel="noopener noreferrer">Source: ' + esc(ex.source.name) + '</a>';
}
// A note built from an explicit string and fret, with a sharp spelling.
var SHARP_SPELLING = [[0,0],[0,1],[1,0],[1,1],[2,0],[3,0],[3,1],[4,0],[4,1],[5,0],[5,1],[6,0]];
function noteAtFret(stringNum, fret){
  var midi = STRING_OPEN[stringNum] + fret;
  var pc = ((midi % 12) + 12) % 12;
  var sp = SHARP_SPELLING[pc];
  var octave = (midi - NATURAL[sp[0]] - sp[1])/12 - 1;
  return note(sp[0], sp[1], octave);
}
function fretEvent(stringNum, fret, finger, dur){
  var ev = {notes:[noteAtFret(stringNum, fret)], dur: dur || '8', fingering:[{s:stringNum, f:fret, finger:finger}]};
  return ev;
}
function buildAlDiMeolaExercises(){
  // Exercises from Al Di Meola and Bob Aslanian, A Guide to Chords,
  // Scales, & Arpeggios (1985). The chord-form grips are transcribed from the book
  // Chord Section diagrams (ADM_FORM_SHAPES at the top level). The remaining book
  // chord sequences and Lesson procedures are regenerated here from chord tone
  // tables, so their written pitches follow the book order.
  var admSource = {name:'Al Di Meola and Bob Aslanian, A Guide to Chords, Scales, & Arpeggios (Hal Leonard)', url:'https://www.halleonard.com/product/604042/al-di-meola-a-guide-to-chords-scales-arpeggios'};
  var admTones = {
    maj:      [[0,0],[2,4],[4,7]],
    maj6:     [[0,0],[2,4],[4,7],[5,9]],
    mmaj7:    [[0,0],[2,3],[4,7],[6,11]],
    m6:       [[0,0],[2,3],[4,7],[5,9]],
    maj9:     [[0,0],[2,4],[4,7],[6,11],[8,14]],
    m9:       [[0,0],[2,3],[4,7],[6,10],[8,14]],
    sixNine:  [[0,0],[2,4],[4,7],[5,9],[8,14]],
    dom9:     [[0,0],[2,4],[4,7],[6,10],[8,14]],
    dom7b9:   [[0,0],[2,4],[4,7],[6,10],[8,13]],
    dom7s9:   [[0,0],[2,4],[4,7],[6,10],[8,15]],
    dom7b5:   [[0,0],[2,4],[4,6],[6,10]],
    dom7s5:   [[0,0],[2,4],[4,8],[6,10]],
    maj7s5:   [[0,0],[2,4],[4,8],[6,11]],
    maj7b5:   [[0,0],[2,4],[4,6],[6,11]],
    sus4:      [[0,0],[3,5],[4,7]],
    sus4dom7: [[0,0],[3,5],[4,7],[6,10]],
    sus4dom9: [[0,0],[3,5],[4,7],[6,10],[8,14]],
    m11:      [[0,0],[2,3],[4,7],[6,10],[10,17]],
    dom9s11:  [[0,0],[2,4],[4,7],[6,10],[8,14],[10,18]],
    dom13:    [[0,0],[2,4],[4,7],[6,10],[12,21]],
    dom13b9:  [[0,0],[2,4],[6,10],[8,13],[12,21]],
    dom13s9:  [[0,0],[2,4],[6,10],[8,15],[12,21]]
  };
  admTones.maj7 = CHORD_TONES.maj7;
  admTones.dom7 = CHORD_TONES.dom7;
  admTones.min = CHORD_TONES.min;
  admTones.m7 = CHORD_TONES.m7;
  admTones.dim7 = CHORD_TONES.dim7;
  admTones.m7b5 = CHORD_TONES.m7b5;
  // --- Warm-up and developing speed: A major over two octaves ---
  var aTonic = rootNote(ROOTS[9], 45, 57, 45);
  var majorSemis = [0,2,4,5,7,9,11];
  function aMajorDegree(k){ return advance(aTonic, k, majorSemis[k % 7] + 12 * Math.floor(k / 7)); }
  var twoOctaves = [];
  var k;
  for (k = 0; k <= 14; k++) twoOctaves.push(aMajorDegree(k));
  for (k = 13; k >= 0; k--) twoOctaves.push(aMajorDegree(k));
  var warmUpCommon = 'This is the warm-up Di Meola and Aslanian put at the front of the book. Use strict alternate picking, down and up, keep the left-hand fingers as close to the strings as possible, and start far slower than the target tempo. Speed comes from evenness, not effort. Keep the whole warm-up to fifteen or twenty minutes and stop before your arms strain.';
  addExercise('al-di-meola', 'Al Di Meola A major warm-up, two octaves',
    'A major scale, two octaves up and down in eighth notes',
    warmUpCommon + ' Play the A major scale up two octaves and back down in eighth notes. In the book this scale is Form I fingering A, starting on the fifth fret of string 6. Read each note on the staff instead of memorising the shape alone, and know which note you are playing at every position.',
    92, singleEvents(twoOctaves, '8'), ROOTS[9].pc,
    'Two octaves up and down with even alternate picking at the target tempo and no strain.', admSource, ['scales']);
  var brokenThirds = [];
  for (k = 0; k <= 12; k++){ brokenThirds.push(aMajorDegree(k)); brokenThirds.push(aMajorDegree(k + 2)); }
  for (k = 14; k >= 2; k--){ brokenThirds.push(aMajorDegree(k)); brokenThirds.push(aMajorDegree(k - 2)); }
  addExercise('al-di-meola', 'Al Di Meola A major broken thirds, two octaves',
    'A major scale in broken thirds, ascending and descending',
    warmUpCommon + ' Now play the same two-octave A major scale in broken thirds: each note together with the note a third above it, climbing to the top of the second octave and then unwinding back down. Once fingerings A and B are secure, the book repeats this warm-up with fingerings C, D and E, which stretch the fingers further. Group the thirds in fours and keep the alternate picking strict.',
    84, singleEvents(brokenThirds, '8'), ROOTS[9].pc,
    'Broken thirds up and down at the target tempo with every third landing cleanly.', admSource, ['scales']);
  addExercise('al-di-meola', 'Al Di Meola A major warm-up in sixteenths',
    'A major scale, two octaves up and down in sixteenth notes',
    warmUpCommon + ' The book builds the warm-up in stages: eighth notes first, then eighth-note triplets, then sixteenth notes. This card is the sixteenth-note stage. Play the two-octave A major scale up and down in sixteenths, starting at a tempo where every note speaks clearly. Only raise the tempo when the scale stays smooth all the way up and back.',
    80, singleEvents(twoOctaves, '16'), ROOTS[9].pc,
    'Sixteenth-note scale up and down at the target tempo with no rushed or swallowed notes.', admSource, ['scales']);
  function admGripEvent(formLabel, toneKey, rootName, dur, label){
    var pos = ADM_FORM_ROOTPOS[formLabel];
    var rootString = pos[0], rootFret = pos[1] + 1;
    var rootMidi = STRING_OPEN[rootString] + rootFret;
    var spec = admRootForName(rootName);
    var rootObj = note(spec.letter, spec.acc, (rootMidi - NATURAL[spec.letter] - spec.acc) / 12 - 1);
    var shape = ADM_FORM_SHAPES[ADM_FORM_GRIPS[formLabel][toneKey]];
    var pairs = shape.map(function(n){
      var str = rootString + n[0];
      return {s: str, f: rootFret + n[1], note: advance(rootObj, n[2], n[3])};
    }).sort(function(a,b){ return b.s - a.s; });
    var ev = {notes: pairs.map(function(p){ return p.note; }), dur: dur, fingering: pairs.map(function(p){ return {s: p.s, f: p.f}; }), rootL: rootObj.l, rootA: rootObj.a};
    if (label) ev.label = label;
    return ev;
  }
  // --- Form I chord families: Lesson One, Steps 1 to 9 ---
  var admRootsByName = {'F':ROOTS[5], 'G':ROOTS[7], 'A':ROOTS[9], 'Bb':ROOTS[10], 'C':ROOTS[0], 'D':ROOTS[2], 'E':ROOTS[4], 'Ab':ROOTS[8]};
  var gRoot = rootNote(ROOTS[7], 43, 54, 48);
  var admFamilies = [
    {tones:['maj','maj7','dom7','maj6'], suffixes:['','maj7','7','maj6']},
    {tones:['min','mmaj7','m7','m6'], suffixes:['m','m(maj7)','m7','m6']},
    {tones:['maj7','maj9','m9','sixNine'], suffixes:['maj7','maj9','m9','6/9']},
    {tones:['dom7','dom9','dom7b9','dom7s9'], suffixes:['7','9','7(b9)','7(#9)']},
    {tones:['dom7','dim7'], suffixes:['7','dim'], extra:'Unlike the other families there is only one switch here, from the dominant 7 to the diminished chord. Any note in a diminished chord can be treated as the root, and the diminished shapes repeat every four frets instead of every twelve.'},
    {tones:['dom7','dom7b5','dom7s5'], suffixes:['7','7(b5)','7(#5)']},
    {tones:['maj7','maj7s5','maj7b5','m7b5'], suffixes:['maj7','maj7(#5)','maj7(b5)','m7(b5)']},
    {tones:['dom7','sus4dom7','m11','dom9s11'], suffixes:['7','7sus4','m11','9(+11)'], extra:'The book also writes the sus4 forms as minor 11 forms (%R%7sus4 or %R%m11, %R%9sus4 or %R%11), so hear the sus4 name and the m11 name as two names for the same grip.'},
    {tones:['dom7','dom13','dom13b9','dom13s9'], suffixes:['7','13','13(b9)','13(#9)']}
  ];
  admFamilies.forEach(function(family){
    var namesAtG = family.suffixes.map(function(sfx){ return 'G' + sfx; });
    var evs = [];
    // The book prints every Form I family as E-form grips at G (root on string 6,
    // third fret) and then directs carrying the same chords up one fret at a time
    // through every position. The grips below are transcribed from those diagrams.
    family.tones.forEach(function(toneKey, ti){
      var label = 'G' + family.suffixes[ti];
      for (var rep = 0; rep < 4; rep++) evs.push(admGripEvent('I', toneKey, 'G', 'q', rep === 0 ? label : null));
    });
    addExercise('al-di-meola', 'Al Di Meola Form I ' + namesAtG.join(' ') + ' switching',
      'G root as printed (E form at the third fret of string 6) - strum each chord four times, then move up one fret at a time through every position',
      'Form I chord switching from Lesson One. The book prints this family as E-form grips at G, with the root on string 6 at the third fret as the guide note. Strum each chord four times in quarter notes before moving on, switching smoothly without shifting the hand position, and name each chord and fret out loud. Once the switching is smooth at G, carry the same chords up one fret at a time through every position on string 6, exactly as Lesson One directs, before you change Form. ' + (family.extra || '').replace(/%R%/g, 'G'),
      66, evs, null,
      'Smooth switching through the whole family at the target tempo, naming each chord as it arrives.', admSource, ['chords']);
  });
  // --- Form I arpeggio studies 1 to 7, in F (Form II in Bb) ---
  function admArpSequence(r, toneKey){
    var up = admTones[toneKey].map(function(t){ return advance(r, t[0], t[1]); });
    var seq = up.slice();
    for (var i = up.length - 2; i >= 0; i--) seq.push(up[i]);
    return seq;
  }
  var admStudies = [
    {num:1, chords:[['F','maj7'],['G','m7'],['G','m7'],['C','dom7'],['F','maj7']], bb:'BbM7 - Cm7 - Cm7 - F7 - BbM7'},
    {num:2, chords:[['F','maj7'],['G','m7'],['A','m7'],['D','dom7'],['G','m7'],['C','dom7'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7 - G7 - Cm7 - F7 - BbM7'},
    {num:3, chords:[['F','maj7'],['G','m7'],['A','m7b5'],['D','dom7'],['G','m7b5'],['C','dom7'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7(b5) - G7 - Cm7(b5) - F7 - BbM7'},
    {num:4, chords:[['F','maj7'],['G','m7'],['A','m7'],['D','dom7b9'],['G','m7'],['C','dom7b9'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7 - G7(b9) - Cm7 - F7(b9) - BbM7', extra:' The flat 9 in the dominant arpeggios is the flattened 9th above the root, so listen for how strongly it pulls back toward the tonic chord.'},
    {num:5, chords:[['F','maj7'],['G','m7'],['A','m7'],['D','dom7b5'],['G','m7'],['C','dom7b5'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7 - G7(b5) - Cm7 - F7(b5) - BbM7'},
    {num:6, chords:[['F','maj7'],['G','m7'],['A','m7'],['Ab','m7'],['G','m7'],['C','dom7'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7 - Dbm7 - Cm7 - F7 - BbM7', extra:' The Abm7 chord is a chromatic passing chord between Am7 and Gm7 on the way back to C7.'},
    {num:7, chords:[['F','maj7'],['G','m7'],['A','m7'],['Bb','maj7'],['C','dom7'],['D','m7'],['E','m7b5'],['F','maj7']], bb:'BbM7 - Cm7 - Dm7 - EbM7 - F7 - Gm7 - Am7(b5) - BbM7'}
  ];
  var admSuffix = {maj7:'M7', m7:'m7', m7b5:'m7(b5)', dom7:'7', dom7b9:'7(b9)', dom7b5:'7(b5)'};
  admStudies.forEach(function(study){
    var seq = [];
    var labels = study.chords.map(function(pair){
      var r = rootNote(admRootsByName[pair[0]], 41, 53, 45);
      seq = seq.concat(admArpSequence(r, pair[1]));
      return chordRootName(r, admSuffix[pair[1]]);
    });
    addExercise('al-di-meola', 'Al Di Meola arpeggio study ' + study.num + ' in F',
      labels.join(' - '),
      'Form I arpeggio study ' + study.num + ' from the book, in F. Play each arpeggio ascending and descending in smooth eighth notes, one chord after another, without pausing at the top of each arpeggio. Read the notes on the staff rather than memorising one fingering, and keep your fingers close to the strings. The book asks for every study to be memorised in every key, so after F, carry this study to the Form II version in Bb: ' + study.bb + '. Then transpose it further through other keys.' + (study.extra || ''),
      84, singleEvents(seq, '8'), ROOTS[5].pc,
      'Every arpeggio in the study ascending and descending at the target tempo, flowing from chord to chord.', admSource, ['arpeggios']);
  });
  // --- Warm-up in eighth-note triplets (book page 8: eighths, triplets, sixteenths, broken thirds) ---
  var tripletEvents = singleEvents(twoOctaves, '8');
  tripletEvents.forEach(function(ev, i){ ev.tupletGroup = Math.floor(i / 3); });
  addExercise('al-di-meola', 'Al Di Meola A major warm-up in eighth-note triplets',
    'A major scale, two octaves up and down in eighth-note triplets',
    warmUpCommon + ' The book builds the warm-up in stages: eighth notes first, then eighth-note triplets, then sixteenth notes, then broken thirds. This card is the triplet stage. Play the two-octave A major scale up and down in eighth-note triplets, three notes to the beat, with strict alternate picking. Group the triplets evenly and keep the downbeat unaccented until the pattern is smooth at a slow tempo.',
    84, tripletEvents, ROOTS[9].pc,
    'Two octaves up and down in even eighth-note triplets at the target tempo.', admSource, ['scales']);
  // --- Form II to X chord families: Lessons Two to Ten, Steps 1 to 9 ---
  // Each form is printed in the book at its own root with its own grips (transcribed
  // in ADM_FORM_SHAPES), repeating the same nine chord families. Strum each chord
  // four times and then move up one fret at a time through every position.
  var admFormGuides = {
    II: 'Form II has its root on string 5 (the book prints C at the third fret of string 5).',
    III: 'Form III has its root on string 6 (the book prints B at the seventh fret of string 6).',
    IV: 'Form IV has its root on string 5 (the book prints E at the seventh fret of string 5).',
    V: 'Form V has its root on string 4 (the book prints F at the third fret of string 4).',
    VI: 'Form VI has its root on string 3 (the book prints Bb at the third fret of string 3).',
    VII: 'Form VII has its root on string 6 (the book prints G at the third fret of string 6, in a different voicing from Form I).',
    VIII: 'Form VIII has its root on string 5 (the book prints C at the third fret of string 5, in a different voicing from Form II).',
    IX: 'Form IX has its root on string 4 (the book prints Ab at the sixth fret of string 4).',
    X: 'Form X has its root on string 4 (the book prints Eb at the first fret of string 4).'
  };
  ['II','III','IV','V','VI','VII','VIII','IX','X'].forEach(function(formLabel){
    var printedRoot = ADM_FORM_ROOTS[formLabel];
    admFamilies.forEach(function(family){
      var names = family.suffixes.map(function(sfx){ return printedRoot + sfx; });
      var evs = [];
      family.tones.forEach(function(toneKey, ti){
        var label = printedRoot + family.suffixes[ti];
        for (var rep = 0; rep < 4; rep++) evs.push(admGripEvent(formLabel, toneKey, printedRoot, 'q', rep === 0 ? label : null));
      });
      addExercise('al-di-meola', 'Al Di Meola Form ' + formLabel + ' ' + names.join(' ') + ' switching',
        printedRoot + ' root as printed - strum each chord four times, then move up one fret at a time through every position',
        'Form ' + formLabel + ' chord switching. ' + admFormGuides[formLabel] + ' Strum each chord four times in quarter notes with a simple down strum before moving on, switching smoothly without shifting the hand position and naming each chord and fret out loud. Once the switching is smooth at ' + printedRoot + ', carry the same chords up one fret at a time through every position before you change Form. ' + (family.extra || '').replace(/%R%/g, printedRoot),
        66, evs, null,
        'Smooth switching through the whole family at the target tempo, naming each chord as it arrives.', admSource, ['chords']);
    });
  });
  // --- Form I and Form II arpeggio fingerings (book pages 63 to 64 and 70 to 71) ---
  var admArpFingerings = [
    ['maj', 'Major'], ['min', 'minor'], ['maj7', 'Major 7'], ['mmaj7', 'minor/Major 7'],
    ['dom7', '7'], ['m7', 'm7'], ['dom7b5', '7(b5)'], ['m7b5', 'm7(b5)'],
    ['dom7s5', '7(#5)'], ['dim7', 'dim7'], ['maj6', 'Major 6'], ['m6', 'm6']
  ];
  function admArpeggioFingeringExercise(formLabel, rootSpec, lo, hi, target, sourceText){
    var rootRef = rootNote(rootSpec, lo, hi, target);
    var seq = [];
    admArpFingerings.forEach(function(pair){ seq = seq.concat(admArpSequence(rootRef, pair[0])); });
    var names = admArpFingerings.map(function(pair){ return rootSpec.name + pair[1]; }).join(', ');
    addExercise('al-di-meola', 'Al Di Meola Form ' + formLabel + ' ' + rootSpec.name + ' arpeggio fingerings',
      names,
      sourceText + ' Each arpeggio is played ascending and descending in smooth eighth notes, one after another, without pausing at the top. ' + names + '. Read the notes on the staff rather than memorising one fingering, keep the left-hand fingers close to the strings, and carry every arpeggio through every position before you change Form.',
      84, singleEvents(seq, '8'), rootSpec.pc,
      'Every arpeggio ascending and descending at the target tempo, flowing from one chord to the next.', admSource, ['arpeggios']);
  }
  admArpeggioFingeringExercise('I', ROOTS[9], 41, 53, 45, 'Form I arpeggio fingerings in A from the book Arpeggio Section (sixth-string root).');
  admArpeggioFingeringExercise('II', ROOTS[2], 45, 57, 50, 'Form II arpeggio fingerings in D from the book Arpeggio Section (fifth-string root).');
  // --- Form II arpeggio studies 1 to 7 in Bb (book pages 72 to 78) ---
  admStudies.forEach(function(study){
    var seq = [];
    var labels = study.chords.map(function(pair){
      var r = rootNote(admRootsByName[pair[0]], 41, 53, 45);
      var r2 = shiftToRange(advance(r, 3, 5), 41, 55);
      seq = seq.concat(admArpSequence(r2, pair[1]));
      return chordRootName(r2, admSuffix[pair[1]]);
    });
    addExercise('al-di-meola', 'Al Di Meola Form II arpeggio study ' + study.num + ' in Bb',
      labels.join(' - '),
      'Form II arpeggio study ' + study.num + ' from the book, in Bb. Play each arpeggio ascending and descending in smooth eighth notes, one chord after another, without pausing at the top of each arpeggio. Read the notes on the staff rather than memorising one fingering, keep your fingers close to the strings, and memorise every study in every key after Bb.' + (study.extra || ''),
      84, singleEvents(seq, '8'), ROOTS[10].pc,
      'Every arpeggio in the study ascending and descending at the target tempo, flowing from chord to chord.', admSource, ['arpeggios']);
  });
  // --- Diminished and whole-tone scales (book pages 58 to 61) ---
  function sharpSpelledNote(midi){
    var pc = ((midi % 12) + 12) % 12;
    var sp = SHARP_SPELLING[pc];
    var octave = (midi - NATURAL[sp[0]] - sp[1]) / 12 - 1;
    return note(sp[0], sp[1], octave);
  }
  function symmetricScaleSequence(startMidi, steps){
    var up = steps.map(function(s){ return sharpSpelledNote(startMidi + s); });
    var seq = up.slice();
    for (var i = up.length - 2; i >= 1; i--) seq.push(up[i]);
    seq.push(up[0]);
    return seq;
  }
  var admSymmetricScales = [
    {name: 'whole-half diminished', steps: [0, 2, 3, 5, 6, 8, 9, 11, 12], text: 'whole step then half step, repeating to the octave. The pattern divides the octave into four equal parts with the top note a diminished octave spelling away from the root, so work it slowly and name each note.'},
    {name: 'half-whole diminished', steps: [0, 1, 3, 4, 6, 7, 9, 10, 12], text: 'half step then whole step, repeating to the octave. This is the diminished scale the Master Guide pairs with dominant chords, so hear how the whole steps drag against the chord.'},
    {name: 'whole-tone', steps: [0, 2, 4, 6, 8, 10, 12], text: 'whole steps only to the octave. Any note in a whole-tone scale may be considered the root, so start the same pattern from each note in turn once the basic fingering is secure.'}
  ];
  admSymmetricScales.forEach(function(scale){
    [[ROOTS[9], 45, 'Form I in A'], [ROOTS[2], 50, 'Form II in D']].forEach(function(rootPair){
      var seq = symmetricScaleSequence(rootPair[1], scale.steps);
      addExercise('al-di-meola', 'Al Di Meola ' + rootPair[0].name + ' ' + scale.name + ' scale',
        rootPair[2] + ' - one octave up and down in eighth notes',
        'Diminished and whole-tone scales from the book Scale Section, ' + rootPair[2] + '. Play in eighth notes, then eighth-note triplets, broken thirds and sixteenths, exactly as the book directs for these pages. Notes ascend by ' + scale.text + ' Keep the left-hand fingers close to the strings and read each note on the staff instead of memorising the pattern alone.',
        84, singleEvents(seq, '8'), rootPair[0].pc,
        'One octave up and down at the target tempo with every step landing cleanly.', admSource, ['scales'], null);
    });
  });
  // --- Funky and chromatic minor pentatonics (book page 47, in A) ---
  // The book prints these over three octaves with position fingerings. Pitches here
  // follow the printed notes: funky adds the D to D# chromatic passing tone to the
  // A minor pentatonic, and chromatic fills each pentatonic gap with passing tones.
  addExercise('al-di-meola', 'Al Di Meola A funky minor pentatonic',
    'A funky minor pentatonic - one octave up and down',
    'A funky minor pentatonic from book page 47, in A: A C D D# E G in each octave, with the D to D# chromatic passing tone that gives the scale its funky edge. The book prints it in three octave positions; this card reads the pitches in one octave, so carry the same notes through the other positions on the fingerboard. Play it over blues patterns II, III and IV and listen for where it fits the changes, without having to play the whole scale every time.',
    92, singleEvents(scaleSequence(aTonic, [0,3,5,6,7,10], [0,2,3,3,4,6]), '8'), ROOTS[9].pc,
    'One octave up and down at the target tempo, hearing the D# passing tone against the D.', admSource, ['scales']);
  addExercise('al-di-meola', 'Al Di Meola A chromatic minor pentatonic',
    'A chromatic minor pentatonic - one octave up and down',
    'A chromatic minor pentatonic from book page 47, in A: A A# B C C# D D# E G G# in each octave. Every gap between the notes of the A minor pentatonic is filled chromatically except the whole-tone step from E to G, which is why the book calls it a scale that sounds right over a whole 12-bar blues progression. The book prints it in three octave positions; this card reads the pitches in one octave, so carry the same notes through the other positions. Use fragments of it over blues patterns II, III and IV instead of always playing the whole scale.',
    92, singleEvents(scaleSequence(aTonic, [0,1,2,3,4,5,6,7,10,11], [0,0,1,2,2,3,3,4,6,6]), '8'), ROOTS[9].pc,
    'One octave up and down at the target tempo, with every chromatic passing tone clean.', admSource, ['scales']);
  // --- Jazz Chord Exercise Studies I and II, 12-bar blues patterns, and tune openings ---
  // Chord symbols below are regenerated as chord tones (root, third, fifth, seventh and
  // the named extensions) strummed four times per chord, the practice procedure the
  // Lessons give for these pages. The book diagram gives the exact grip.
  function admRootForName(name){
    var letter = LETTERS.indexOf(name.charAt(0));
    var acc = name.indexOf('#') >= 0 ? 1 : name.indexOf('b') >= 0 ? -1 : 0;
    var pc = ((NATURAL[letter] + acc) % 12 + 12) % 12;
    return {name: name, letter: letter, acc: acc, pc: pc};
  }
  var admSuffixTones = {
    '': 'maj', 'M7': 'maj7', 'maj7': 'maj7', 'm7': 'm7', 'm': 'min', '6': 'maj6', 'M6': 'maj6', 'm6': 'm6',
    'mM7': 'mmaj7', 'M9': 'maj9', 'm9': 'm9', '6/9': 'sixNine', '7': 'dom7', '9': 'dom9',
    '7(b9)': 'dom7b9', '7(#9)': 'dom7s9', '7(b5)': 'dom7b5', '7(#5)': 'dom7s5',
    '13': 'dom13', '13(b9)': 'dom13b9', '13(#9)': 'dom13s9', '9(#11)': 'dom9s11',
    '7sus4': 'sus4dom7', '9sus4': 'sus4dom9', 'm11': 'm11', 'sus4': 'sus4', 'dim': 'dim7', 'dim7': 'dim7',
    'm7(b5)': 'm7b5'
  };
  function admStrumEvents(tokens){
    var evs = [];
    tokens.forEach(function(token){
      var match = token.match(/^([A-G](?:#|b)?)(.*)$/);
      if (!match) return;
      var rootName = match[1];
      var suffix = match[2];
      if (suffix.indexOf('/') >= 0 && suffix !== '6/9') suffix = suffix.split('/')[0];
      var toneKey = admSuffixTones[suffix] || 'dom7';
      var r = rootNote(admRootForName(rootName), 43, 54, 48);
      for (var rep = 0; rep < 4; rep++) evs.push(chordEvent(r, admTones[toneKey], 'q', rep === 0 ? token : null));
    });
    return evs;
  }
  function admChordSequenceExercise(title, subtitle, desc, tokens, keyRootPc, sigMode, bpm){
    var sig = null;
    if (sigMode && keyRootPc !== null){
      var tonicRef = rootNote(admRootForName(ROOTS[keyRootPc].name), 43, 54, 48);
      sig = keySignatureFor(tonicRef, sigMode);
    }
    addExercise('al-di-meola', title, subtitle, desc, bpm || 72, admStrumEvents(tokens), keyRootPc,
      'Every chord change clean at the target tempo, naming each chord and position as it arrives.', admSource, ['chords'], sig);
  }
  var admJazzStudies = [
    {set: 'I', num: 1, form: 'Form I in F', page: 80, sigRoot: 'F', chords: 'FM7 Gm7 Am7 BbM7 C7 Dm7 Em7(b5) FM7'},
    {set: 'I', num: 2, form: 'Form II in Bb', page: 80, sigRoot: 'Bb', chords: 'BbM7 Cm7 Dm7 EbM7 F7 Gm7 Am7(b5) BbM7'},
    {set: 'I', num: 3, form: 'Form I in F', page: 80, sigRoot: 'F', chords: 'FM7 F#dim Gm7 G#dim Am7 BbM7 BbM6 Bdim C7 C#dim Dm7 D#dim Em7(b5) FM7'},
    {set: 'I', num: 4, form: 'Form II in Bb', page: 80, sigRoot: 'Bb', chords: 'BbM7 Bdim Cm7 C#dim Dm7 EbM7 EbM6 Edim F7 F#dim Gm7 G#dim Am7(b5) BbM7'},
    {set: 'I', num: 5, form: 'Form I in F', page: 80, sigRoot: 'F', chords: 'BbM7 BbM6 Am7 D9 D7(b9) Gm GmM7 Gm7 Gm6 C9 C7(b9) FM7'},
    {set: 'I', num: 6, form: 'Form II in Bb', page: 81, sigRoot: 'Bb', chords: 'EbM7 EbM6 Dm7 G9 G7(b9) Cm CmM7 Cm7 Cm6 F7 BbM7'},
    {set: 'I', num: 7, form: 'Form I in F', page: 81, sigRoot: 'F', chords: 'C7 Bdim BbM7 BbM6 Am AmM7 Am7 Am6 D9 D7(b9) Gm GmM7 Gm7 C9 C7(b9) FM7'},
    {set: 'I', num: 8, form: 'Form II in Bb', page: 81, sigRoot: 'Bb', chords: 'F7 Edim EbM7 EbM6 Dm DmM7 Dm7 Dm6 G9 G7(b9) Cm CmM7 Cm7 Cm6 F7 BbM7'},
    {set: 'I', num: 9, form: 'Form I in F', page: 81, sigRoot: 'F', chords: 'C7 C7(b5) Bm7(b5) E7(b5) Am7(b5) D7(b5) Gm7(b5) C7(b5) FM7'},
    {set: 'I', num: 10, form: 'Form I in F', page: 81, sigRoot: 'F', chords: 'F7(b5) Fdim Em7(b5) Ebdim Dm7(b5) Dbdim Cm7(b5) Cbdim F7(b5) Bb6/9'},
    {set: 'II', num: 1, form: 'Form III in A', page: 82, sigRoot: 'A', chords: 'AM7 Bm7 C#m7 DM7 E7 F#m7 G#m7(b5) AM7'},
    {set: 'II', num: 2, form: 'Form III in A', page: 82, sigRoot: 'A', chords: 'E7 DM7 DM6 C#m7 C#m6 Bm7 Bm6 AM7 AM6'},
    {set: 'II', num: 3, form: 'Form IV in D', page: 82, sigRoot: 'D', chords: 'DM7 Em7 F#m7 GM7 A7 Bm7 C#m7(b5) DM7'},
    {set: 'II', num: 4, form: 'Form IV in D', page: 82, sigRoot: 'D', chords: 'A7 GM7 GM6 F#m7 F#m6 Em7 Em6 DM7 DM6'},
    {set: 'II', num: 5, form: 'Form V in Eb', page: 82, sigRoot: 'Eb', chords: 'EbM7 Fm7 Gm7 AbM7 Bb7 Cm7 Dm7(b5) EbM7'},
    {set: 'II', num: 6, form: 'Form V in Eb', page: 82, sigRoot: 'Eb', chords: 'Bb7 AbM7 AbM6 Gm7 Gm6 Fm7 Fm6 EbM7 EbM6'},
    {set: 'II', num: 7, form: 'Form VI in Ab', page: 83, sigRoot: 'Ab', chords: 'AbM7 Bbm7 Cm7 DbM7 Eb7 Fm7 Gm7(b5) AbM7'},
    {set: 'II', num: 8, form: 'Form VI in Ab', page: 83, sigRoot: 'Ab', chords: 'Eb7 DbM7 DbM6 Cm7 Cm6 Bbm7 Bbm6 AbM7 AbM6'},
    {set: 'II', num: 9, form: 'Form VII in F', page: 83, sigRoot: 'F', chords: 'FM7 FM6 Gm7 Gm6 Am7 Am6 BbM7 C7 Dm7 Em7(b5) FM7'},
    {set: 'II', num: 10, form: 'Form VIII in C', page: 83, sigRoot: 'C', chords: 'CM7 CM6 Dm7 Dm6 Em7 Em6 FM7 FM6 G7 Am7 Bm7(b5) CM7'},
    {set: 'II', num: 11, form: 'Form IX in G', page: 83, sigRoot: 'G', chords: 'GM7 GM6 Am7 Am6 Bm7 Bm6 CM7 CM6 D7 Em7 F#m7(b5) GM7'},
    {set: 'II', num: 12, form: 'Form X in Eb', page: 83, sigRoot: 'Eb', chords: 'EbM7 EbM6 Fm7 Fm6 Gm7 Gm6 AbM7 AbM6 Ab7 Cm7 Dm7(b5) EbM7'}
  ];
  admJazzStudies.forEach(function(study){
    var tokens = study.chords.split(' ');
    var sigRootSpec = admRootForName(study.sigRoot);
    admChordSequenceExercise('Al Di Meola Jazz Chord Studies ' + study.set + ' exercise ' + study.num,
      study.form + ' - ' + tokens.join(' - '),
      'Jazz Chord Exercise Studies ' + study.set + ', exercise ' + study.num + ' (' + study.form + ', book page ' + study.page + '). Strum each chord four times with a simple down strum, switch smoothly without shifting the hand position, and name each chord and position out loud. Memorise the exercise, then practice it in other positions just as the chord Forms were practiced, moving the root up the guide string one fret at a time.',
      tokens, sigRootSpec.pc, 'major');
  });
  var admBluesPatterns = [
    {num: 'I', tonic: 'G', mode: 'mixolydian', chords: 'G G G G C C G G D7 C G D7'},
    {num: 'II', tonic: 'G', mode: 'mixolydian', chords: 'G7 C7 G7 G7 C7 C7 G7 G7 D7 C7 G7 C7 G7 D7'},
    {num: 'III', tonic: 'G', mode: 'mixolydian', chords: 'G7 C9 G7 G7 C9 C9 G7 G7 D9 C9 G7 G#dim Am7 D7(b9)'},
    {num: 'IV', tonic: 'G', mode: 'aeolian', chords: 'Gm Cm Gm Gm Cm Cm Gm Gm D7 Cm Gm D7'},
    {num: 'V', tonic: 'G', mode: 'aeolian', chords: 'Gm7 Cm7 Gm7 Gm7 G7 Cm7 Cm7 Gm7 Gm7 D7 Cm7 Gm7 D7'},
    {num: 'VI', tonic: 'G', mode: 'aeolian', chords: 'Gm7 Adim7 D7(b9) D7(b9) Gm7 Adim7 Gm7 G7 Cm7 Dm7 EbM7 EbM6 Gm7 Adim7 Gm7 Am7(b5) D7(b9) D7(b9) Gm7 Bb A Ab'},
    {num: 'VII', tonic: 'G', mode: 'mixolydian', chords: 'G7 C9 G7 G7 C9 C9 G7 Am7 Bm7 Bbm7 Am7 D9 D7(b9) G7 Bbm7 Am7 D7(b9)'},
    {num: 'VIII', tonic: 'G', mode: 'mixolydian', chords: 'G7 C9 G7 G7 C9 C7(b9) G7 Am7 Bm7 E7(b9) Am7 D9 D7(b9) Bm7 E7(b9) Am7 D7(b9)'},
    {num: 'IX', tonic: 'Eb', mode: 'mixolydian', chords: 'B7 E9 Bb7 Eb9 A7 D9 Ab7 Db9 G7 C9 Gb7 Cb9 F7 Bb9 Bbm7 Eb9 A7sus4/E A7 Ab7sus4/Eb Ab7 G7sus4/D G7 Cm7 F9 Bb7 F7 Cm9 B7(b9) G7sus4/D G7(#5) Gb7sus4/Db Gb7(#5)'},
    {num: 'X', tonic: 'G', mode: 'mixolydian', chords: 'C7 C7 G7 G7 C7 C7 G7 G7sus4 G7 Db9 C7 C7(b9) G7 Gb7 F7 E7 D7 G7 D7 Am7 D9 D7(b9) Bm7 Bb7 Am7 Ab7'},
    {num: 'XI', tonic: 'G', mode: 'mixolydian', chords: 'G7 C7 G#dim Am7 A#dim Bm7 CM7 C#dim Dm7 G9 G7(b9) C7 G7 C7 F9 Bb7 Eb9 Am7 A#dim Bm7 E9 D7 G7 D7 Am7 D9 A#m7 D#9 Bm7 Bb7 Am7 Ab7'},
    {num: 'XII', tonic: 'G', mode: 'mixolydian', chords: 'G7 Cm7(b5) F#7(b5) Bm7(b5) E7(b5) Am7(b5) D7(b5) G7sus4 G7 Db9 C7 G7 Gm7 C9 Bbm7 Eb9 Am7 D9 Bm7 E9 E7(b9) D7 G7 D7 Am7 D9 Ab7sus4 Ab7 G7 Bbm7 Am7 D7(b9) D7(b9)'},
    {num: 'XIII', tonic: 'F', mode: 'mixolydian', chords: 'FM7 F7 Bb7 F7sus4 F7 Fm7 Bb9 Abm7 Db9 Fm7 Gm7 Ab7sus4/Eb Ab7 DbM7 DbM6 FM7 C7 Gm7 FM7 Cm7(b5) DbM7 C7(b9) C13(b9)'}
  ];
  admBluesPatterns.forEach(function(pattern){
    var tokens = pattern.chords.split(' ');
    var tonicSpec = admRootForName(pattern.tonic);
    admChordSequenceExercise('Al Di Meola 12-bar blues pattern ' + pattern.num,
      'Basic chords and substitutions in ' + pattern.tonic + ' - ' + tokens.slice(0, 6).join(' - ') + ' and on',
      '12-bar blues pattern ' + pattern.num + ' from the book blues section (pages 85 to 91). Part A of the pattern gives the basic chords and part B gives the substitutions and progressions, so learn the substitutions as well as the basic changes and memorise the whole pattern in every position. Strum each chord four times with a simple down strum, name each chord and position, and then begin to improvise over the changes with the scales and arpeggios from the earlier lessons.',
      tokens, tonicSpec.pc, pattern.mode);
  });
  var admTunes = [
    {name: 'Ritmo De La Noche', page: 92, sigRoot: 'B', chords: 'Bm7 F#7 A7 E7sus4 Em7 Dmaj7 Gmaj7 Dmaj7 Bm7 F#7 Bm7', desc: 'Ritmo De La Noche opening chords from the book tune section. This card covers the opening section changes only. Work the chords and then the melody from the book in several positions, study part A (basic changes) and part B (melody) separately, and only then begin to improvise over the basic changes.'},
    {name: 'Dinner Music Of The Gods', page: 95, sigRoot: 'B', chords: 'Bm F#7 Bm Bsus4 Bm F#sus4 F#7 Bm', desc: 'Dinner Music Of The Gods opening chords from the book tune section. This card covers the opening section changes only. Work the chords and then the melody from the book in different positions, study part A (basic changes) and part B (melody) separately, and only then begin to improvise over the basic changes.'},
    {name: "Al Di's Dream Theme", page: 100, sigRoot: 'D', chords: 'Bm7 Dmaj7 Amaj7 Dmaj7 Amaj7 E7 Dmaj7 Amaj7', desc: "Al Di's Dream Theme opening chords from the book tune section. This card covers the opening section changes only. Work the chords and then the melody from the book in different positions, study part A (basic changes) and part B (melody) separately, and only then begin to improvise over the basic changes."},
    {name: 'Lady Of Rome, Sister Of Brazil', page: 103, sigRoot: 'A', chords: 'Bm7 Dm7 C#m7 F#7(b9) Bm7 E7(b9) Amaj7 G6/A', desc: 'Lady Of Rome, Sister Of Brazil opening chords from the book tune section. This card covers the opening section changes only. Work the chords and then the melody from the book in different positions, study part A (basic changes) and part B (melody) separately, and only then begin to improvise over the basic changes.'}
  ];
  admTunes.forEach(function(tune){
    var tokens = tune.chords.split(' ');
    var sigSpec = admRootForName(tune.sigRoot);
    admChordSequenceExercise('Al Di Meola ' + tune.name + ' opening chords',
      'Book page ' + tune.page + ' - ' + tokens.join(' - '),
      tune.desc,
      tokens, sigSpec.pc, 'aeolian');
  });
}
function buildFingerExercises(){
  var base = 5, evs = [], s, f, finger;
  // 1. Chromatic crawl up the neck across the strings, then back down.
  evs = [];
  for (s = 6; s >= 1; s--) for (finger = 1; finger <= 4; finger++) evs.push(fretEvent(s, base + finger - 1, finger));
  for (s = 1; s <= 6; s++) for (finger = 4; finger >= 1; finger--) evs.push(fretEvent(s, base + finger - 1, finger));
  addExercise('finger','Chromatic crawl, position V','1-2-3-4 across every string',
    'One finger per fret, one string at a time. Keep the fingers hovering just above the frets and let only the playing finger press down.', 100, evs, null,
    'Play the whole crawl evenly at the target tempo with no buzzing or muted notes.', null, ['4-notes-per-string']);
  // 2. Same crawl starting in seventh position.
  evs = [];
  for (s = 6; s >= 1; s--) for (finger = 1; finger <= 4; finger++) evs.push(fretEvent(s, 7 + finger - 1, finger));
  for (s = 1; s <= 6; s++) for (finger = 4; finger >= 1; finger--) evs.push(fretEvent(s, 7 + finger - 1, finger));
  addExercise('finger','Chromatic crawl, position VII','1-2-3-4 across every string',
    'The same crawl higher up the neck, where the frets are closer together. Relax the thumb and keep the wrist straight.', 100, evs, null,
    'Even tone on every string at the target tempo.', null, ['4-notes-per-string']);
  // 3. Spider pattern 1-3-2-4.
  evs = [];
  var spider = [1,3,2,4];
  for (s = 6; s >= 1; s--) for (var i = 0; i < 4; i++){ finger = spider[i]; evs.push(fretEvent(s, base + finger - 1, finger)); }
  for (s = 1; s <= 6; s++) for (var j = 3; j >= 0; j--){ finger = spider[j]; evs.push(fretEvent(s, base + finger - 1, finger)); }
  addExercise('finger','Spider crawl','1-3-2-4 across every string',
    'The crossed finger order forces true independence. Slow right down if finger 3 drags finger 2 with it.', 96, evs, null,
    'No finger lifts early or presses late at the target tempo.', null, ['4-notes-per-string']);
  // 4. Legato hammer-ons and pull-offs, fingers 1-3.
  evs = [];
  for (s = 6; s >= 1; s--){ evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+2, 3)); evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+2, 3)); }
  for (s = 1; s <= 6; s++){ evs.push(fretEvent(s, base+2, 3)); evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+2, 3)); evs.push(fretEvent(s, base, 1)); }
  addExercise('finger','Legato 1-3','Hammer on, pull off, every string',
    'No picking after the first note on each string. Hammer firmly from just above the fret and pull off downward.', 100, evs, null,
    'Hammered notes speak as clearly as picked notes at the target tempo.');
  // 5. Legato 1-4 stretch.
  evs = [];
  for (s = 6; s >= 1; s--){ evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+3, 4)); evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+3, 4)); }
  for (s = 1; s <= 6; s++){ evs.push(fretEvent(s, base+3, 4)); evs.push(fretEvent(s, base, 1)); evs.push(fretEvent(s, base+3, 4)); evs.push(fretEvent(s, base, 1)); }
  addExercise('finger','Legato 1-4 stretch','Hammer on, pull off, widest stretch',
    'The full one-finger-per-fret stretch. If the ring finger cannot reach cleanly today, drop the tempo, not the form.', 92, evs, null,
    'Clean stretch with a relaxed hand at the target tempo.');
  // 6. Single-string alternate-picking bursts.
  evs = [];
  [6,3,1].forEach(function(str){
    for (var rep = 0; rep < 2; rep++) for (finger = 1; finger <= 4; finger++) evs.push(fretEvent(str, base + finger - 1, finger));
  });
  [1,3,6].forEach(function(str){
    for (var rep2 = 0; rep2 < 2; rep2++) for (finger = 4; finger >= 1; finger--) evs.push(fretEvent(str, base + finger - 1, finger));
  });
  addExercise('finger','Single-string picking bursts','Alternate picking, strings 6, 3 and 1',
    'Descend each string once, then climb back up. Alternate every eighth note and keep the pick strokes small and even.', 100, evs, null,
    'Down and up strokes indistinguishable at the target tempo.');
}

function buildScaleExercises(){
  var majorPentatonicType = {key:'majorPentatonic', name:'major pentatonic scale', semis:[0,2,4,7,9], letters:[0,1,2,4,5], bpm:96};
  var minorPentatonicType = {key:'minorPentatonic', name:'minor pentatonic scale', semis:[0,3,5,7,10], letters:[0,2,3,4,6], bpm:96};
  var types = [
    {key:'major',     name:'major scale',       semis:[0,2,4,5,7,9,11], letters:[0,1,2,3,4,5,6]},
    {key:'dorian',    name:'Dorian',            semis:[0,2,3,5,7,9,10], letters:[0,1,2,3,4,5,6]},
    {key:'phrygian',  name:'Phrygian',          semis:[0,1,3,5,7,8,10], letters:[0,1,2,3,4,5,6]},
    {key:'lydian',    name:'Lydian',            semis:[0,2,4,6,7,9,11], letters:[0,1,2,3,4,5,6]},
    {key:'mixolydian',name:'Mixolydian',        semis:[0,2,4,5,7,9,10], letters:[0,1,2,3,4,5,6]},
    {key:'naturalMinor', name:'natural minor',  semis:[0,2,3,5,7,8,10], letters:[0,1,2,3,4,5,6]},
    {key:'locrian',   name:'Locrian',           semis:[0,1,3,5,6,8,10], letters:[0,1,2,3,4,5,6]},
    {key:'harmonicMinor', name:'harmonic minor', semis:[0,2,3,5,7,8,11], letters:[0,1,2,3,4,5,6]},
    {key:'jazzMelodicMinor', name:'jazz melodic minor', semis:[0,2,3,5,7,9,11], letters:[0,1,2,3,4,5,6]},
    {key:'bebop',     name:'bebop dominant scale', semis:[0,2,4,5,7,9,10,11], letters:[0,1,2,3,4,5,6,6]},
    majorPentatonicType,
    minorPentatonicType
  ];
  // --- One-position patterns ---
  // A hand position is a four-fret window on a fretboard that runs to fret 17,
  // the limit the fingering solver already uses. A pattern starts on a tonic
  // inside the window and climbs scale degrees, staying on the current string
  // while the next note sits in the window there and moving to the next higher
  // string otherwise. It ends at the highest note the window holds on that
  // path and then descends back to the starting tonic. String 6 roots therefore
  // run two octaves or a little over, and patterns live only when the run covers
  // at least one octave. Each note carries its string, fret and finger so the
  // solver reproduces the pattern instead of choosing a different position.
  var MAX_SCALE_FRET = 17;
  var MIN_PATTERN_RANGE = 12;
  var RANGE_INTERVAL_NAMES = ['', 'minor second', 'major second', 'minor third', 'major third', 'fourth', 'tritone', 'fifth', 'minor sixth', 'major sixth', 'minor seventh', 'major seventh'];
  function tonicAtMidi(root, midi){
    var octave = (midi - NATURAL[root.letter] - root.acc) / 12 - 1;
    return note(root.letter, root.acc, octave);
  }
  function assignmentKey(assignment){
    return assignment.map(function(entry){ return entry.s + ':' + entry.f; }).join(',');
  }
  function comparePatterns(first, second){
    return first.startMidi - second.startMidi || second.startString - first.startString || first.windowLowFret - second.windowLowFret;
  }
  function positionAssignment(root, type, windowLowFret, startString, startFret){
    var startMidi = STRING_OPEN[startString] + startFret;
    if (((startMidi % 12) + 12) % 12 !== root.pc) return null;
    var numDegrees = type.semis.length;
    var assignment = [{deg:0, s:startString, f:startFret}];
    var currentString = startString;
    var offsetSemitones = 0;
    for (var degree = 1; degree <= 40; degree++){
      var cycle = Math.floor(degree / numDegrees);
      offsetSemitones = type.semis[degree % numDegrees] + 12 * cycle;
      var targetMidi = startMidi + offsetSemitones;
      var placed = null;
      for (var candidateString = currentString; candidateString >= 1; candidateString--){
        var candidateFret = targetMidi - STRING_OPEN[candidateString];
        if (candidateFret >= windowLowFret && candidateFret <= windowLowFret + 3){ placed = {deg:degree, s:candidateString, f:candidateFret}; break; }
      }
      if (!placed) break;
      assignment.push(placed);
      currentString = placed.s;
    }
    var lastOffset = type.semis[assignment[assignment.length - 1].deg % numDegrees] + 12 * Math.floor(assignment[assignment.length - 1].deg / numDegrees);
    if (lastOffset < MIN_PATTERN_RANGE) return null;
    var minFret = assignment[0].f, maxFret = assignment[0].f;
    assignment.forEach(function(entry){ minFret = Math.min(minFret, entry.f); maxFret = Math.max(maxFret, entry.f); });
    return {tonic: tonicAtMidi(root, startMidi), startMidi: startMidi, startString: startString, startFret: startFret, windowLowFret: windowLowFret, assignment: assignment, rangeSemitones: lastOffset, minFret: minFret, maxFret: maxFret};
  }
  function positionPatterns(root, type){
    var patterns = [];
    var seenKeys = {};
    for (var windowLowFret = 1; windowLowFret + 3 <= MAX_SCALE_FRET; windowLowFret++){
      for (var startString = 6; startString >= 1; startString--){
        for (var startFret = windowLowFret; startFret <= windowLowFret + 3; startFret++){
          var pattern = positionAssignment(root, type, windowLowFret, startString, startFret);
          if (!pattern) continue;
          var key = assignmentKey(pattern.assignment);
          if (seenKeys[key]) continue;
          seenKeys[key] = true;
          patterns.push(pattern);
        }
      }
    }
    patterns.sort(comparePatterns);
    return patterns;
  }
  function patternEvents(pattern, type){
    var numDegrees = type.semis.length;
    function eventFor(entry){
      var cycle = Math.floor(entry.deg / numDegrees);
      var degreeIndex = entry.deg % numDegrees;
      var pitch = advance(pattern.tonic, type.letters[degreeIndex] + 7 * cycle, type.semis[degreeIndex] + 12 * cycle);
      var finger = entry.f - pattern.minFret + 1;
      return {notes:[pitch], dur:'8', fingering:[{s:entry.s, f:entry.f, finger:finger}]};
    }
    var events = pattern.assignment.map(eventFor);
    for (var entryIndex = pattern.assignment.length - 2; entryIndex >= 0; entryIndex--) events.push(eventFor(pattern.assignment[entryIndex]));
    return events;
  }
  function rangePhrase(pattern){
    var wholeOctaves = Math.floor(pattern.rangeSemitones / 12);
    var remainderSemitones = pattern.rangeSemitones % 12;
    var octavePhrase = wholeOctaves === 1 ? 'one octave' : wholeOctaves === 2 ? 'two octaves' : wholeOctaves + ' octaves';
    if (!remainderSemitones) return octavePhrase;
    return octavePhrase + ' plus a ' + RANGE_INTERVAL_NAMES[remainderSemitones];
  }
  function patternDescription(root, type, pattern){
    return 'Sing each note name before you play it. The root sits on string ' + pattern.startString + ' at fret ' + pattern.startFret + ' and the whole run stays inside frets ' + pattern.minFret + ' to ' + pattern.maxFret + ', so the hand never moves. ' + root.name + ' ' + type.name + ' in one position, ' + rangePhrase(pattern) + ' up and down.';
  }
  // --- Horizontal and position-shifting scales ---
  // Three notes per string assigns ascending degrees three at a time from
  // string 6 to string 1, shifting on every string change. One string
  // assigns one octave of ascending degrees to a single string, shifting
  // along it. Both pin string, fret and finger per note like the
  // one-position patterns, and both unwind by reversing the entries.
  function scaleEntryEvent(entry){
    return {notes:[entry.pitch], dur:'8', fingering:[{s:entry.s, f:entry.f, finger:entry.finger}]};
  }
  function scaleEntriesEvents(entries){
    var events = entries.map(scaleEntryEvent);
    for (var entryIndex = entries.length - 2; entryIndex >= 0; entryIndex--) events.push(scaleEntryEvent(entries[entryIndex]));
    return events;
  }
  function threePerStringEntries(tonic, type){
    var numDegrees = type.semis.length;
    var entries = [];
    for (var i = 0; i < 18; i++){
      var cycle = Math.floor(i / numDegrees);
      var degreeIndex = i % numDegrees;
      var pitch = advance(tonic, type.letters[degreeIndex] + 7 * cycle, type.semis[degreeIndex] + 12 * cycle);
      var stringNum = 6 - Math.floor(i / 3);
      entries.push({pitch: pitch, s: stringNum, f: pitch.m - STRING_OPEN[stringNum], finger: 1});
    }
    for (var group = 0; group < 6; group++){
      var first = entries[group * 3], second = entries[group * 3 + 1], third = entries[group * 3 + 2];
      var thirdFinger = third.f - first.f >= 3 ? 4 : 3;
      second.finger = Math.min(thirdFinger - 1, Math.max(2, 1 + second.f - first.f));
      third.finger = thirdFinger;
    }
    return entries;
  }
  function oneStringEntries(tonic, type, stringNum){
    var entries = [];
    for (var i = 0; i <= type.semis.length; i++){
      var cycle = Math.floor(i / type.semis.length);
      var degreeIndex = i % type.semis.length;
      var pitch = advance(tonic, type.letters[degreeIndex] + 7 * cycle, type.semis[degreeIndex] + 12 * cycle);
      entries.push({pitch: pitch, s: stringNum, f: pitch.m - STRING_OPEN[stringNum], finger: (i % 4) + 1});
    }
    return entries;
  }
  function scaleTypeByKey(key){
    for (var i = 0; i < types.length; i++) if (types[i].key === key) return types[i];
    return null;
  }
  ROOTS.forEach(function(root){
    var tonic = rootNote(root, 41, 52, 48);
    types.forEach(function(type){
      var patterns = positionPatterns(root, type);
      patterns.forEach(function(pattern, patternIndex){
        var plainTitle = root.name + ' ' + type.name;
        var title = patternIndex === 0 ? plainTitle : plainTitle + ', position ' + (patternIndex + 1);
        addExercise('scales', title,
          root.name + ' - root on string ' + pattern.startString + ' at fret ' + pattern.startFret + ', frets ' + pattern.minFret + ' to ' + pattern.maxFret + ', ' + rangePhrase(pattern) + ' up and down',
          patternDescription(root, type, pattern),
          type.bpm || 92, patternEvents(pattern, type), root.pc,
          'Play up and down in one position, at the target tempo, with no hesitation at the octave.', null, null, qualityKeySignature(pattern.tonic, type.key));
      });
    });
    // Pentatonics: major then minor pentatonic in the same hand position.
    // Both patterns share one window and one starting tonic, and the first
    // combined card keeps the plain pentatonics title the catalogue had before
    // the pentatonics also became separate position exercises above.
    var combinedPentatonics = [];
    var seenCombinedKeys = {};
    for (var pentWindowLowFret = 1; pentWindowLowFret + 3 <= MAX_SCALE_FRET; pentWindowLowFret++){
      for (var pentStartString = 6; pentStartString >= 1; pentStartString--){
        for (var pentStartFret = pentWindowLowFret; pentStartFret <= pentWindowLowFret + 3; pentStartFret++){
          var majorPattern = positionAssignment(root, majorPentatonicType, pentWindowLowFret, pentStartString, pentStartFret);
          var minorPattern = positionAssignment(root, minorPentatonicType, pentWindowLowFret, pentStartString, pentStartFret);
          if (!majorPattern || !minorPattern) continue;
          var combinedKey = assignmentKey(majorPattern.assignment) + '|' + assignmentKey(minorPattern.assignment);
          if (seenCombinedKeys[combinedKey]) continue;
          seenCombinedKeys[combinedKey] = true;
          combinedPentatonics.push({major: majorPattern, minor: minorPattern});
        }
      }
    }
    combinedPentatonics.sort(function(first, second){ return comparePatterns(first.major, second.major); });
    combinedPentatonics.forEach(function(combined, combinedIndex){
      var plainPentatonicTitle = root.name + ' pentatonics';
      addExercise('scales', combinedIndex === 0 ? plainPentatonicTitle : plainPentatonicTitle + ', position ' + (combinedIndex + 1),
        root.name + ' major pentatonic, then ' + root.name + ' minor pentatonic - root on string ' + combined.major.startString + ' at fret ' + combined.major.startFret + ', frets ' + combined.major.minFret + ' to ' + combined.major.maxFret,
        'Two five-note shapes on one tonic in the same hand position. Notice how the minor shape is the major shape of the relative major, three frets up.',
        96, patternEvents(combined.major, majorPentatonicType).concat(patternEvents(combined.minor, minorPentatonicType)), root.pc,
        'Both shapes clean at the target tempo, pivoting between them without a pause.');
    });
    // Major scale in thirds over two octaves.
    var scaleUp = [];
    var majorSemi = [0,2,4,5,7,9,11];
    var majorLetters = [0,1,2,3,4,5,6];
    for (var degree = 0; degree <= 14; degree++) scaleUp.push(advance(tonic, majorLetters[degree % 7] + 7 * Math.floor(degree / 7), majorSemi[degree % 7] + 12 * Math.floor(degree / 7)));
    var thirds = [];
    for (degree = 0; degree <= 12; degree++){ thirds.push(scaleUp[degree]); thirds.push(scaleUp[degree + 2]); }
    for (degree = 14; degree >= 2; degree--){ thirds.push(scaleUp[degree]); thirds.push(scaleUp[degree - 2]); }
    addExercise('scales', root.name + ' major scale in thirds',
      root.name + ' major - thirds up, thirds down over two octaves',
      'Every pair is a third apart. This is the pattern that turns scales into melodies, so phrase it musically.',
      84, singleEvents(thirds, '8'), root.pc,
      'Thirds ring evenly at the target tempo with no stops between pairs.');
    // Horizontal three-notes-per-string scales and one-string scales.
    ['major', 'dorian', 'naturalMinor'].forEach(function(typeKey){
      var shiftType = scaleTypeByKey(typeKey);
      var shiftStartFret = ((root.pc - STRING_OPEN[6]) % 12 + 12) % 12;
      if (shiftStartFret === 0) shiftStartFret = 12;
      var shiftTonic = tonicAtMidi(root, STRING_OPEN[6] + shiftStartFret);
      var shiftEntries = threePerStringEntries(shiftTonic, shiftType);
      var shiftFits = shiftEntries.every(function(entry){ return entry.f >= 1 && entry.f <= MAX_SCALE_FRET; });
      if (shiftFits){
        addExercise('scales', root.name + ' ' + shiftType.name + ', three notes per string',
          root.name + ' - three notes per string from string 6, shifting on every string',
          'Horizontal three-notes-per-string scale. Play three ascending notes on string 6, shift as you cross to string 5, and keep shifting on every string until string 1, then unwind the same path. The hand moves on every string change instead of staying in one position.',
          shiftType.bpm || 92, scaleEntriesEvents(shiftEntries), root.pc,
          'Up and down with clean shifts at every string change at the target tempo, with no pause at the top.', null, ['3-notes-per-string'], qualityKeySignature(shiftTonic, shiftType.key));
      }
    });
    ['major', 'naturalMinor'].forEach(function(typeKey){
      var oneType = scaleTypeByKey(typeKey);
      var chosen = null;
      for (var stringNum = 6; stringNum >= 1 && !chosen; stringNum--){
        var startFret = ((root.pc - STRING_OPEN[stringNum]) % 12 + 12) % 12;
        if (startFret >= 1 && startFret <= 5) chosen = {s: stringNum, f: startFret};
      }
      if (!chosen) return;
      var oneTonic = tonicAtMidi(root, STRING_OPEN[chosen.s] + chosen.f);
      var oneEntries = oneStringEntries(oneTonic, oneType, chosen.s);
      var oneFits = oneEntries.every(function(entry){ return entry.f >= 1 && entry.f <= MAX_SCALE_FRET; });
      if (!oneFits) return;
      addExercise('scales', root.name + ' ' + oneType.name + ' on one string',
        root.name + ' - one octave on string ' + chosen.s + ' from fret ' + chosen.f + ', shifting along the string',
        'Horizontal scale on a single string. Every note sits on string ' + chosen.s + ', so the hand shifts along the neck as the frets climb from ' + chosen.f + ' to ' + (chosen.f + 12) + '. The fingers cycle 1-2-3-4 and the thumb follows the shift, one octave up and down.',
        80, scaleEntriesEvents(oneEntries), root.pc,
        'One octave up and down with clean shifts and no stops at the top at the target tempo.', null, null, qualityKeySignature(oneTonic, oneType.key));
    });
  });
}

function triadCascade(rootNoteObj, toneTable){
  // [toneIndex, octaveShift] pairs: root position, first and second inversion, then back down.
  var asc = [[0,0],[1,0],[2,0],[1,0],[2,0],[0,1],[2,0],[0,1],[1,1]];
  var desc = [[1,1],[0,1],[2,0],[0,1],[2,0],[1,0],[2,0],[1,0],[0,0]];
  function at(p){
    var t = toneTable[p[0]];
    return advance(rootNoteObj, t[0] + 7*p[1], t[1] + 12*p[1]);
  }
  return asc.map(at).concat(desc.map(at));
}
function buildTriadExercises(){
  ROOTS.forEach(function(root){
    var tonic = rootNote(root, 45, 52, 48);
    addExercise('triads', root.name + ' major triad cascade',
      root.name + ' - root position, first and second inversion',
      'Climb through the three inversions, then descend back through them. Name each inversion as you reach it.',
      84, singleEvents(triadCascade(tonic, CHORD_TONES.maj), '8'), root.pc,
      'All three inversions in one motion at the target tempo.');
    addExercise('triads', root.name + ' minor triad cascade',
      root.name + 'm - root position, first and second inversion',
      'Same cascade with a flattened third. Listen for how much darker the same fingers sound.',
      84, singleEvents(triadCascade(tonic, CHORD_TONES.min), '8'), root.pc,
      'All three inversions in one motion at the target tempo.', null, null, qualityKeySignature(tonic, 'min'));
    var d = triadCascade(tonic, CHORD_TONES.dim);
    var a = triadCascade(tonic, CHORD_TONES.aug);
    addExercise('triads', root.name + ' diminished & augmented cascades',
      root.name + 'dim, then ' + root.name + 'aug',
      'The tense diminished cascade, then the floating augmented one. Augmented triads divide the octave into three equal parts.',
      80, singleEvents(d.concat(a), '8'), root.pc,
      'Both cascades clean at the target tempo without pinky collapse on the stretch.', null, null, null);
  });
}

// The first single-position window that fits an ascending run, one note
// per string inside a four-fret span, or nothing when no window fits.
// The window fixes the CAGED position of the run: its strings and frets.
function cagedShapeFor(ascending){
  for (var startString = 6; startString >= ascending.length; startString--){
    var frets = ascending.map(function(n, i){ return n.m - STRING_OPEN[startString - i]; });
    if (Math.min.apply(null, frets) < 0) continue;
    if (Math.max.apply(null, frets) - Math.min.apply(null, frets) <= 3){
      return {startString: startString, endString: startString - ascending.length + 1, minFret: Math.min.apply(null, frets), maxFret: Math.max.apply(null, frets)};
    }
  }
  return null;
}
function liesInCagedShape(ascending){
  return cagedShapeFor(ascending) !== null;
}
function cagedShapeText(shape){
  return 'strings ' + shape.startString + ' to ' + shape.endString + ' around frets ' + shape.minFret + ' to ' + shape.maxFret;
}
function buildArpeggioExercises(){
  var types = [
    {key:'maj', name:'major arpeggio', bpm:84, octave:true, tonesText:'root, third, fifth and the octave'},
    {key:'min', name:'minor arpeggio', bpm:84, octave:true, tonesText:'root, flattened third, fifth and the octave'},
    {key:'maj7', name:'major 7 arpeggio', bpm:92, ninth:true, tonesText:'root, third, fifth, seventh and ninth'},
    {key:'dom7', name:'dominant 7 arpeggio', bpm:92, ninth:true, tonesText:'root, third, fifth, flattened seventh and ninth'},
    {key:'m7',   name:'minor 7 arpeggio', bpm:92, ninth:true, tonesText:'root, flattened third, fifth, flattened seventh and ninth'}
  ];
  ROOTS.forEach(function(root){
    var tonic = rootNote(root, 45, 54, 48);
    types.forEach(function(t){
      var tones = CHORD_TONES[t.key].slice();
      if (t.octave) tones.push([7, 12]);
      var seq = arpeggioSequence(tonic, tones, t.ninth);
      var ascending = seq.slice(0, tones.length + (t.ninth ? 1 : 0));
      var shape = cagedShapeFor(ascending);
      var shapeNote = shape ? ' This arpeggio lies in a single CAGED shape on ' + cagedShapeText(shape) + '.' : '';
      addExercise('arpeggios', root.name + ' ' + t.name,
        root.name + CHORD_SUFFIX[t.key] + ' - up to ' + (t.octave ? 'the octave' : 'the 9th') + ' and back',
        'Play ' + t.tonesText + ', then unwind. Land the top note with the same touch as the first.' + shapeNote,
        t.bpm, singleEvents(seq, '8'), root.pc,
        'Out and back at the target tempo with every note ringing into the next.', null, null, qualityKeySignature(tonic, t.key));
      // Shifting version of the same arpeggio where the CAGED shape travels:
      // play the shape, then shift up one position and play the same tones
      // one octave higher on the next lower string set, then unwind.
      if (shape && shape.minFret >= 1 && shape.startString >= ascending.length + 1){
        var shiftEntryList = [];
        var shiftOk = true;
        ascending.forEach(function(n, i){
          var stringNum = shape.startString - i;
          var fret = n.m - STRING_OPEN[stringNum];
          shiftEntryList.push({pitch: n, s: stringNum, f: fret, finger: fret - shape.minFret + 1});
        });
        var upperEntries = ascending.map(function(n, i){
          var pitch = advance(n, 7, 12);
          var stringNum = shape.startString - 1 - i;
          return {pitch: pitch, s: stringNum, f: pitch.m - STRING_OPEN[stringNum], finger: 1};
        });
        var upperMinFret = Math.min.apply(null, upperEntries.map(function(e){ return e.f; }));
        var upperMaxFret = Math.max.apply(null, upperEntries.map(function(e){ return e.f; }));
        if (upperMinFret < 1 || upperMaxFret > 17 || upperMaxFret - upperMinFret > 3) shiftOk = false;
        if (shiftOk){
          upperEntries.forEach(function(entry){ entry.finger = entry.f - upperMinFret + 1; });
          shiftEntryList = shiftEntryList.concat(upperEntries);
          var shiftEvents = shiftEntryList.map(function(entry){ return {notes:[entry.pitch], dur:'8', fingering:[{s: entry.s, f: entry.f, finger: entry.finger}]}; });
          for (var shiftIndex = shiftEntryList.length - 2; shiftIndex >= 0; shiftIndex--){
            var backEntry = shiftEntryList[shiftIndex];
            shiftEvents.push({notes:[backEntry.pitch], dur:'8', fingering:[{s: backEntry.s, f: backEntry.f, finger: backEntry.finger}]});
          }
          addExercise('arpeggios', root.name + ' ' + t.name + ', shifting positions',
            root.name + CHORD_SUFFIX[t.key] + ' - CAGED shape shifting up one position',
            'The same arpeggio as shifting positions. Play it in the single CAGED shape on ' + cagedShapeText(shape) + ', then shift up the neck and play the same tones one octave higher on strings ' + upperEntries[0].s + ' to ' + upperEntries[upperEntries.length - 1].s + ' around frets ' + upperMinFret + ' to ' + upperMaxFret + ' without stopping, then unwind through both shapes.',
            t.bpm, shiftEvents, root.pc,
            'Both shapes at the target tempo with a clean shift between them, no pause, and every note ringing into the next.', null, ['1-note-per-string'], qualityKeySignature(tonic, t.key));
        }
      }
    });
    var halfDim = arpeggioSequence(tonic, CHORD_TONES.m7b5, true);
    var dimSeq = arpeggioSequence(tonic, CHORD_TONES.dim7, false);
    var halfShape = cagedShapeFor(halfDim.slice(0, 5));
    var dimShape = cagedShapeFor(dimSeq.slice(0, 4));
    var combinedShapeNote = halfShape && dimShape ? ' Both arpeggios lie in single CAGED shapes, the half-diminished on ' + cagedShapeText(halfShape) + ' and the diminished on ' + cagedShapeText(dimShape) + '.'
      : halfShape ? ' The half-diminished lies in a single CAGED shape on ' + cagedShapeText(halfShape) + '.'
      : dimShape ? ' The diminished lies in a single CAGED shape on ' + cagedShapeText(dimShape) + '.' : '';
    addExercise('arpeggios', root.name + ' half-diminished & diminished arpeggios',
      root.name + 'm7b5, then ' + root.name + 'dim7',
      'The half-diminished reaches the 9th like the others. The diminished seventh divides the octave into four equal minor thirds, so its top note is the root one octave up.' + combinedShapeNote,
      88, singleEvents(halfDim.concat(dimSeq), '8'), root.pc,
      'Both arpeggios at the target tempo, with the diminished shapes spotted by their minor thirds.', null, null, qualityKeySignature(tonic, 'm7b5'));
  });
}

// A chord root spelled a given number of letter steps and semitones from another root note.
function chordInKey(tonicNoteObj, letterSteps, semitones){
  return advance(tonicNoteObj, letterSteps, semitones);
}
function shiftToRange(n, lo, hi){
  var out = {l:n.l, a:n.a, o:n.o, m:n.m};
  while (out.m < lo){ out.o += 1; out.m += 12; }
  while (out.m > hi){ out.o -= 1; out.m -= 12; }
  return out;
}
function compBars(chordSpecs, tonesByType){
  // chordSpecs: [{rootNoteObj, type}] - one bar each: chord (quarter), rest (eighth),
  // chord (eighth, the and of 2), rest (quarter), chord (quarter, beat 4).
  var tones = tonesByType || SHELL_TONES;
  var evs = [];
  chordSpecs.forEach(function(cs){
    var label = cs.label || chordRootName(cs.rootNoteObj, CHORD_SUFFIX[cs.type]);
    var specTones = cs.tones || tones[cs.type];
    var mk = function(dur){
      var ev = chordEvent(cs.rootNoteObj, specTones, dur, label, cs.bassString);
      if (cs.pinNotes) ev.pinNotes = true;
      return ev;
    };
    evs.push(mk('q'));
    evs.push({notes:[], dur:'8r'});
    evs.push(mk('8'));
    evs.push({notes:[], dur:'qr'});
    evs.push(mk('q'));
  });
  return evs;
}
function buildCompingProgressions(){
  ROOTS.forEach(function(root){
    var tonic = shiftToRange(rootNote(root, 45, 52, 48), 43, 54);
    var ii = shiftToRange(chordInKey(tonic, 1, 2), 43, 54);
    var v = shiftToRange(chordInKey(tonic, 4, 7), 43, 54);
    var specsMajor = [
      {rootNoteObj: ii, type:'m7', role:'ii'},
      {rootNoteObj: v, type:'dom7', role:'V'},
      {rootNoteObj: tonic, type:'maj7', role:'I'}
    ];
    var specsMinor = [
      {rootNoteObj: ii, type:'m7b5', role:'ii'},
      {rootNoteObj: v, type:'dom7', role:'V'},
      {rootNoteObj: tonic, type:'m7', role:'i'}
    ];
    function withFinalTonic(specs, tones, tonicType){
      var evs = compBars(specs, tones);
      evs.push(chordEvent(tonic, tones[tonicType], 'w', chordRootName(tonic, CHORD_SUFFIX[tonicType])));
      return evs;
    }
    addExercise('shell', root.name + ' major ii-V-I shell voicings',
      'ii-V-I in ' + root.name + ' major - beat 1, and of 2, beat 4',
      'Shell voicings for each chord, one bar apiece, then a whole-note tonic to finish. Keep the comping rhythm feather-light and the harmonic rhythm exact.',
      84, withFinalTonic(specsMajor, SHELL_TONES, 'maj7'), root.pc,
      'Three bars in time at the target tempo with clean rests and a settled final tonic.');
    addExercise('shell', root.name + ' minor ii-V-i shell voicings',
      'ii-V-i in ' + root.name + ' minor - beat 1, and of 2, beat 4',
      'The half-diminished ii chord is where minor-key jazz lives. Lean on the tritone guide tones into the dominant.',
      84, withFinalTonic(specsMinor, SHELL_TONES, 'm7'), root.pc,
      'Three bars in time at the target tempo with clean rests and a settled final tonic minor.', null, null, qualityKeySignature(tonic, 'aeolian'));
    addExercise('chords', root.name + ' major ii-V-I full voicings',
      'ii-V-I in ' + root.name + ' major - full grips, beat 1, and of 2, beat 4',
      'Full four-note seventh-chord grips for each chord, one bar apiece, then a whole-note tonic to finish. Move the hand only as far as the next grip demands, and keep the comping rhythm feather-light.',
      84, withFinalTonic(specsMajor, CHORD_TONES, 'maj7'), root.pc,
      'Three bars in time at the target tempo with clean changes, muted rests, and a settled final tonic.');
    addExercise('chords', root.name + ' minor ii-V-i full voicings',
      'ii-V-i in ' + root.name + ' minor - full grips, beat 1, and of 2, beat 4',
      'Full grips for the half-diminished ii, the dominant and the minor tonic, one bar apiece. The flattened fifth of the half-diminished grip is the note that gives the chord its name.',
      84, withFinalTonic(specsMinor, CHORD_TONES, 'm7'), root.pc,
      'Three bars in time at the target tempo with clean changes, muted rests, and a settled final tonic minor.', null, null, qualityKeySignature(tonic, 'aeolian'));
  });
}
function buildVoicingTransitionExercises(){
  // Same chord, changing voicing: root on the 6th string, root on the 5th
  // string, then each inversion in turn, one comping bar per voicing.
  ROOTS.forEach(function(root){
    function voicingSpecs(type, tones){
      var root6 = rootNote(root, 40, 51, 46);
      var root5 = rootNote(root, 45, 56, 50);
      var mid = rootNote(root, 43, 54, 48);
      var name6 = chordRootName(root6, CHORD_SUFFIX[type]);
      var name5 = chordRootName(root5, CHORD_SUFFIX[type]);
      var specs = [
        {rootNoteObj: root6, type: type, tones: tones[type], bassString: 6, label: name6 + ' 6'},
        {rootNoteObj: root5, type: type, tones: tones[type], bassString: 5, label: name5 + ' 5'}
      ];
      for (var rot = 1; rot < tones[type].length; rot++){
        specs.push({rootNoteObj: mid, type: type, tones: rotatedTones(tones[type], rot), pinNotes: true, label: name5 + ' inv' + rot});
      }
      return specs;
    }
    function transitions(cat, title, subtitle, desc, typeA, typeB, tones, criteria, sigQuality){
      var specs = voicingSpecs(typeA, tones).concat(voicingSpecs(typeB, tones));
      var tonicRef = rootNote(root, 45, 52, 48);
      addExercise(cat, title, subtitle, desc, 76, compBars(specs, tones), root.pc, criteria, null, null, qualityKeySignature(tonicRef, sigQuality));
    }
    var changeCriteria = 'Every voicing change lands on beat 1 at the target tempo, with the new grip formed before the barline passes.';
    transitions('shell', root.name + ' major shell voicing changes',
      root.name + 'maj7 and ' + root.name + '7 - same chord, changing voicing',
      'The chord stays the same while the voicing changes bar by bar: root on the sixth string, root on the fifth string, then each inversion in turn, first for ' + root.name + 'maj7 and then for ' + root.name + '7. Labels 6 and 5 name the root string and inv1, inv2 name the inversion.',
      'maj7', 'dom7', SHELL_TONES, changeCriteria, 'maj');
    transitions('shell', root.name + ' minor shell voicing changes',
      root.name + 'm7 and ' + root.name + 'm7b5 - same chord, changing voicing',
      'The chord stays the same while the voicing changes bar by bar: root on the sixth string, root on the fifth string, then each inversion in turn, first for ' + root.name + 'm7 and then for ' + root.name + 'm7b5. Labels 6 and 5 name the root string and inv1, inv2 name the inversion.',
      'm7', 'm7b5', SHELL_TONES, changeCriteria, 'm7');
    transitions('chords', root.name + ' major full-voicing changes',
      root.name + 'maj7 and ' + root.name + '7 - same chord, changing grip',
      'The chord stays the same while the grip changes bar by bar: root on the sixth string, root on the fifth string, then each inversion in turn, first for ' + root.name + 'maj7 and then for ' + root.name + '7. Labels 6 and 5 name the root string and inv1 to inv3 name the inversion.',
      'maj7', 'dom7', CHORD_TONES, changeCriteria, 'maj');
    transitions('chords', root.name + ' minor full-voicing changes',
      root.name + 'm7 and ' + root.name + 'm7b5 - same chord, changing grip',
      'The chord stays the same while the grip changes bar by bar: root on the sixth string, root on the fifth string, then each inversion in turn, first for ' + root.name + 'm7 and then for ' + root.name + 'm7b5. Labels 6 and 5 name the root string and inv1 to inv3 name the inversion.',
      'm7', 'm7b5', CHORD_TONES, changeCriteria, 'm7');
  });
}
function buildStrummingExercises(){
  // One genre per row, each with one example progression at a fixed tonic.
  // The pattern is a rhythm study, so it is not generated per key and the
  // exercise carries no key root or signature. Pattern tokens are one attack per
  // token: D and U are down- and up-stroke chord attacks, B and F are the
  // single root and fifth bass notes used by country boom-chick, and . is a
  // rest. The rest of the token is the duration, so Dq is a quarter-note
  // down stroke and .8r is an eighth-note rest. Direction words live in the
  // subtitle and description because the staff shows attacks and rests only.
  var POWER_TONES = [[0,0],[4,7]];
  var genres = [
    {name:'folk', bpm:84, tonic:'G', tonicType:'maj',
      chords:[[0,0,'maj'],[4,7,'maj'],[5,9,'min'],[3,5,'maj']], progression:'I-V-vi-IV',
      pattern:['Dq','D8','U8','.8r','U8','D8','U8'],
      patternText:'down on 1, down-up on 2, silent upstroke on 3, up on the and of 3, down-up on 4',
      desc:'Strum %NAMES% with the folk pattern in the subtitle. Let the down stroke on beat 1 ring for a full quarter-note beat, keep the upstroke on beat 3 silent by brushing past the strings without attacking them, and keep the wrist loose so the down-up pairs on beats 2 and 4 stay even.',
      criteria:'Two bars per chord at the target tempo with the beat 1 down stroke ringing, the beat 3 upstroke silent and every chord change landing on beat 1.'},
    {name:'country boom-chick', bpm:96, tonic:'G', tonicType:'maj',
      chords:[[0,0,'maj'],[3,5,'maj'],[4,7,'maj'],[0,0,'maj']], progression:'I-IV-V-I',
      pattern:['Bq','Dq','Fq','Dq'],
      patternText:'root bass on 1, chord on 2, fifth bass on 3, chord on 4',
      desc:'Play the root of each chord as a single bass note on beat 1, a short muted chord on beat 2, the fifth of the same chord as a single bass note on beat 3 and a short muted chord on beat 4. Keep the two chord hits dry and percussive and let the bass notes carry beats 1 and 3.',
      criteria:'Two bars per chord at the target tempo with root and fifth bass notes on beats 1 and 3 and dry muted chords on beats 2 and 4.'},
    {name:'pop rock', bpm:100, tonic:'G', tonicType:'maj',
      chords:[[0,0,'maj'],[4,7,'maj'],[5,9,'min'],[3,5,'maj']], progression:'I-V-vi-IV',
      pattern:['D8','U8','D8','.8r','U8','.8r','D8','U8'],
      patternText:'down-up-down through beats 1 and 2, up on 3 and down-up on 4',
      desc:'Strum %NAMES% with short even eighth-note strokes. Attack beats 1, 2 and 4 with down strokes and beat 3 with an up stroke, mute the two eighth-note rests instead of letting the chord ring through them, and land each chord change on beat 1.',
      criteria:'Two bars per chord at the target tempo with down strokes on beats 1, 2 and 4, an up stroke on beat 3 and silent rests.'},
    {name:'punk rock', bpm:148, tonic:'G', tonicType:'power',
      chords:[[0,0,'power'],[3,5,'power'],[4,7,'power']], progression:'I-IV-V power chords',
      pattern:['D8','D8','D8','D8','D8','D8','D8','D8'],
      patternText:'down stroke on every eighth note',
      desc:'Strum %NAMES% as two-note power chords with a down stroke on every eighth note. Keep the strokes short and even, accent beats 1, 2, 3 and 4 without slowing the offbeats, and change chords without a gap.',
      criteria:'Two bars per chord at the target tempo with a down stroke on every eighth note and no gaps at the chord changes.'},
    {name:'funk', bpm:92, tonic:'A', tonicType:'m7',
      chords:[[0,0,'m7'],[3,5,'dom7'],[6,10,'dom7']], progression:'i7-IV7-bVII7',
      pattern:['D16','.16r','.16r','U16','.16r','.16r','D16','.16r','.16r','U16','D16','.16r','.16r','U16','.16r','.16r'],
      patternText:'sixteenth-note hits on 1, the a of 1, the and of 2, the e of 3, the and of 3 and the e of 4',
      desc:'Play %NAMES% as short muted sixteenth-note hits. Count every sixteenth out loud as 1 e and a, 2 e and a and so on, squeeze the fretting hand to mute each hit, and let the rests stay completely silent.',
      criteria:'Two bars per chord at the target tempo with short muted hits on the sixteenth notes in the subtitle and silent rests between them.'},
    {name:'reggae', bpm:74, tonic:'G', tonicType:'maj',
      chords:[[0,0,'maj'],[3,5,'maj'],[4,7,'maj']], progression:'I-IV-V',
      pattern:['.qr','.8r','U8','.qr','.8r','U8'],
      patternText:'up-stroke chop on the and of 2 and the and of 4 only',
      desc:'Strum %NAMES% only on the offbeats. Play a short muted up-stroke chop on the and of 2 and on the and of 4, keep beats 1, 2, 3 and 4 silent, and release the fretting-hand pressure between chops so each hit stops almost as soon as it sounds.',
      criteria:'Two bars per chord at the target tempo with sound only on the and of 2 and the and of 4 and silent beats everywhere else.'},
    {name:'bossa nova', bpm:78, tonic:'G', tonicType:'maj7',
      chords:[[0,0,'maj7'],[5,9,'m7'],[1,2,'m7'],[4,7,'dom7']], progression:'I-vi-ii-V',
      pattern:['Dq','.8r','U8','.8r','D8','.8r','U8'],
      patternText:'down on 1, up on the and of 2, down on the and of 3, up on the and of 4',
      desc:'Strum %NAMES% with small even strokes and let the down stroke on beat 1 ring. Keep the strokes on the and of 2, the and of 3 and the and of 4 light and short, and change chords without filling the eighth-note rests.',
      criteria:'Two bars per chord at the target tempo with four strokes per bar at the points in the subtitle and clean chord changes on beat 1.'},
    {name:'blues shuffle', bpm:98, tonic:'A', tonicType:'dom7',
      chords:[[0,0,'dom7'],[3,5,'dom7'],[0,0,'dom7'],[4,7,'dom7']], progression:'I7-IV7-I7-V7',
      pattern:['D8','U8','D8','U8','D8','U8','D8','U8'],
      patternText:'alternating down-up eighth notes with a shuffle feel',
      desc:'Strum %NAMES% in eighth notes and play each pair of eighth notes as a long-short shuffle pair instead of two even eighths, so the stroke after each beat lands late. Accent the down stroke on every beat and keep the up strokes lighter.',
      criteria:'Two bars per chord at the target tempo with shuffle pairs on every beat, accented down strokes and clean changes on beat 1.'}
  ];
  function tonesFor(type){ return type === 'power' ? POWER_TONES : CHORD_TONES[type]; }
  function suffixFor(type){ return type === 'power' ? '5' : CHORD_SUFFIX[type]; }
  function rootForName(name){
    for (var i = 0; i < ROOTS.length; i++){ if (ROOTS[i].name === name) return ROOTS[i]; }
    return ROOTS[0];
  }
  genres.forEach(function(genre){
    var tonic = shiftToRange(rootNote(rootForName(genre.tonic), 45, 52, 48), 43, 54);
    var chordNames = [];
    var specs = genre.chords.map(function(ch){
      var chordRoot = shiftToRange(chordInKey(tonic, ch[0], ch[1]), 43, 54);
      var label = chordRootName(chordRoot, suffixFor(ch[2]));
      if (chordNames.indexOf(label) < 0) chordNames.push(label);
      return {rootNoteObj: chordRoot, type: ch[2], label: label};
    });
    var evs = [];
    specs.forEach(function(spec){
      for (var bar = 0; bar < 2; bar++){
        var labelled = false;
        genre.pattern.forEach(function(token){
          var kind = token.charAt(0);
          var dur = token.slice(1);
          if (kind === '.') evs.push({notes:[], dur: dur});
          else if (kind === 'B') evs.push({notes:[spec.rootNoteObj], dur: dur});
          else if (kind === 'F') evs.push({notes:[advance(spec.rootNoteObj, 4, 7)], dur: dur});
          else {
            evs.push(chordEvent(spec.rootNoteObj, tonesFor(spec.type), dur, labelled ? '' : spec.label));
            labelled = true;
          }
        });
      }
    });
    evs.push(chordEvent(tonic, tonesFor(genre.tonicType), 'w', chordRootName(tonic, suffixFor(genre.tonicType))));
    addExercise('strumming', genre.name.charAt(0).toUpperCase() + genre.name.slice(1) + ' strumming',
      genre.progression + ' - ' + genre.patternText,
      genre.desc.replace('%NAMES%', chordNames.join(', ')),
      genre.bpm, evs, null, genre.criteria, null, ['new'], null);
  });
}
function drop2Voicing(rootNoteObj, typeKey){
  // Close position root-third-fifth-seventh, then drop the fifth down an octave.
  var tones = CHORD_TONES[typeKey];
  var fifthSemis = tones[2][1] - 12;
  if (rootNoteObj.m + fifthSemis < 40) fifthSemis = tones[2][1]; // dropped fifth would fall below the low E string - keep it in close position
  var notes = [
    advance(rootNoteObj, tones[2][0], fifthSemis),
    advance(rootNoteObj, tones[0][0], tones[0][1]),
    advance(rootNoteObj, tones[1][0], tones[1][1]),
    advance(rootNoteObj, tones[3][0], tones[3][1])
  ];
  notes.sort(function(a,b){ return a.m - b.m; });
  return notes;
}
function buildDrop2Exercises(){
  ROOTS.forEach(function(root){
    var tonic = shiftToRange(rootNote(root, 47, 54, 50), 43, 54);
    var ii = shiftToRange(chordInKey(tonic, 1, 2), 43, 54);
    var v = shiftToRange(chordInKey(tonic, 4, 7), 43, 54);
    var evs = [];
    [[tonic,'maj7'],[ii,'m7'],[v,'dom7'],[tonic,'maj7']].forEach(function(pair){
      evs.push({notes: drop2Voicing(pair[0], pair[1]), dur:'h', label: chordRootName(pair[0], CHORD_SUFFIX[pair[1]])});
    });
    [[tonic,'m7'],[ii,'m7b5'],[v,'dom7'],[tonic,'m7']].forEach(function(pair){
      evs.push({notes: drop2Voicing(pair[0], pair[1]), dur:'h', label: chordRootName(pair[0], CHORD_SUFFIX[pair[1]])});
    });
    addExercise('drop2', root.name + ' drop-2 progressions',
      'I-ii-V-I in ' + root.name + ' major, then i-ii-V-i in ' + root.name + ' minor',
      'Each chord is a drop-2 voicing played as a half note. Follow any single voice across the eight chords and notice how little it needs to move.',
      72, evs, root.pc,
      'All eight voicings at the target tempo with each voice moving by the smallest step available.', null, null, null);
  });
}
function buildLineExercises(){
  ROOTS.forEach(function(root){
    var tonic = rootNote(root, 48, 55, 50);
    var ii = chordInKey(tonic, 1, 2);
    var v = chordInKey(tonic, 4, 7);
    var bars = [
      {rootNoteObj: ii, type:'m7'},
      {rootNoteObj: v, type:'dom7'},
      {rootNoteObj: tonic, type:'maj7'}
    ];
    var seq = [];
    bars.forEach(function(bar){
      var tones = CHORD_TONES[bar.type].concat([[8,14]]); // root,3,5,7,9
      var pattern = [0,1,2,3,4,3,2,1];
      pattern.forEach(function(idx){
        var t = tones[idx];
        seq.push(advance(bar.rootNoteObj, t[0], t[1]));
      });
    });
    // Chromatic approach into the final tonic, then the tonic itself (octave up).
    var finalTonic = advance(tonic, 7, 12);
    seq.push(advance(finalTonic, -1, -1));
    seq.push(finalTonic);
    addExercise('lines', root.name + ' ii-V-I chord-tone line',
      'ii-V-I in ' + root.name + ' major - eighth-note line',
      'One bar of chord tones plus the 9th per chord, then a chromatic approach note into the tonic. Phrase the bar in two groups of four and breathe at the bar line.',
      88, singleEvents(seq, '8'), root.pc,
      'The whole line in one breath at the target tempo, landing on the tonic precisely on the beat.');
  });
}
function buildCreatorExercises(){
  var tomoSource = {name:'TomoFujitaMusic on YouTube', url:'https://www.youtube.com/watch?v=w2R4IodFMi0'};
  var evs = [], s, p, i, finger;
  // --- Tomo Fujita: chromatic permutations 1212 3212 3432 1234 and reverse ---
  var upPatterns = [[1,2,1,2],[3,2,1,2],[3,4,3,2],[1,2,3,4],[4,3,4,3],[2,3,4,3]];
  var downPatterns = [[2,3,4,3],[4,3,4,3],[1,2,3,4],[3,4,3,2],[3,2,1,2],[1,2,1,2]];
  for (s = 6; s >= 1; s--){
    p = upPatterns[6 - s];
    for (i = 0; i < 4; i++){ finger = p[i]; evs.push(fretEvent(s, 4 + finger, finger)); }
  }
  for (s = 1; s <= 6; s++){
    p = downPatterns[s - 1];
    for (i = 0; i < 4; i++){ finger = p[i]; evs.push(fretEvent(s, 4 + finger, finger)); }
  }
  addExercise('creators', 'Tomo Fujita chromatic permutations',
    '1212 3212 3432 1234 4343 2343 up the strings, then the same patterns in reverse',
    'Stay in fifth position with one finger per fret on frets 5 to 8. Play one four-note finger pattern on each string from string 6 up to string 1, using 1212 on string 6, 3212 on string 5, 3432 on string 4, 1234 on string 3, 4343 on string 2 and 2343 on string 1. Then unwind back down to string 6 playing the same patterns in reverse order. Alternate pick every note. Go super slow and mute with both hands so unplayed strings stay silent and no pick noise carries between strings. Tomo treats cleanliness at a slow tempo as the whole point of the exercise, so speed up only when every string change is silent.',
    60, evs, null,
    'All twelve patterns even and silent at the target tempo with no pick noise between strings.',
    tomoSource, ['4-notes-per-string']);
  // --- Tomo Fujita: triad approach over C, F, Bb, Eb ---
  var triadNotes = [];
  [0, 5, 10, 3].forEach(function(rootIdx){
    var tonic = rootNote(ROOTS[rootIdx], 45, 52, 48);
    triadNotes = triadNotes.concat(triadCascade(tonic, CHORD_TONES.maj));
  });
  addExercise('creators', 'Tomo Fujita triad approach',
    'C, F, Bb and Eb triads through every inversion',
    'Play each major triad as a cascade through root position, first inversion and second inversion, then descend back through the inversions before moving on. Work through the roots in this order: C, then F, then Bb, then Eb. Name each inversion out loud as you reach it and keep one settled hand position per inversion. Tomo uses this triad approach over blues and jazz changes, so aim to hear where each chord tone sits against the root rather than only drilling finger shapes.',
    84, singleEvents(triadNotes, '8'), null,
    'All four triads through every inversion at the target tempo with each inversion named as it arrives.',
    tomoSource);
  // --- Tomo Fujita: root 3rd 7th swing groove ---
  var bb = shiftToRange(rootNote(ROOTS[10], 45, 54, 48), 43, 54);
  var eb = chordInKey(bb, 3, 5);
  var fChord = chordInKey(bb, 4, 7);
  var grooveSpecs = [
    {rootNoteObj: bb, type: 'dom7'},
    {rootNoteObj: eb, type: 'dom7'},
    {rootNoteObj: bb, type: 'dom7'},
    {rootNoteObj: fChord, type: 'dom7'}
  ];
  addExercise('creators', 'Tomo Fujita root 3rd 7th groove',
    'Bb7 shell voicings over a blues in Bb',
    'Play only the root, third and flat seventh of each dominant chord and leave the fifth out. The progression is Bb7 to Eb7 back to Bb7 and then F7, one bar each. Play each shell short and muted on beat 1, on the and of 2, and on beat 4, with a swing feel in the eighth notes. Let the rests stay completely silent and keep the hits tight enough to function as percussion. Listen for how the third and flat seventh of each shell pull toward the next chord.',
    92, compBars(grooveSpecs, SHELL_TONES), null,
    'Four bars of tight muted shell hits in time at the target tempo with silent rests.',
    tomoSource);
  // --- Jack Gardiner: triad pairs ---
  function triadPairSequence(tonic, semis){
    function degree(k){
      var oct = Math.floor(k / 7);
      var idx = k % 7;
      return advance(tonic, idx + oct * 7, semis[idx] + oct * 12);
    }
    var seq = [];
    for (var d = 0; d <= 4; d++){
      var a = d, b = d + 2, c = d + 4, e = d + 6;
      [a, b, c, b, c, e, e, c, b, c, b, a].forEach(function(k){ seq.push(degree(k)); });
    }
    return seq;
  }
  var dDorian = rootNote(ROOTS[2], 45, 52, 48);
  addExercise('creators', 'Jack Gardiner Dorian triad pairs',
    'Adjacent triads paired in D Dorian',
    'In D Dorian, pair each triad with the triad built a third above it. For each pair, play the lower triad first and then continue into the upper triad in the same direction, then unwind in reverse. The first pair is D-F-A followed by F-A-C, the next pair is E-G-B followed by G-B-D, and the pairs continue through F-A-C with A-C-E, through G-B-D with B-D-F, and finish with A-C-E paired with C-E-G. Hearing the two triads lock together as one shape is the point of the exercise, so group each pair as a single gesture rather than as two separate arpeggios.',
    84, singleEvents(triadPairSequence(dDorian, [0,2,3,5,7,9,10]), '8'), ROOTS[2].pc,
    'Each pair played as one gesture at the target tempo with both triads clearly heard.',
    {name:'Jack Gardiner on YouTube', url:'https://www.youtube.com/watch?v=FgevCIVPNhE'}, null, qualityKeySignature(dDorian, 'dorian'));
  var gMixo = rootNote(ROOTS[7], 45, 52, 48);
  addExercise('creators', 'Jack Gardiner Mixolydian triad pairs',
    'Adjacent triads paired in G Mixolydian',
    'In G Mixolydian, pair each triad with the triad built a third above it. For each pair, play the lower triad first and then continue into the upper triad in the same direction, then unwind in reverse. The first pair is G-B-D followed by B-D-F, the next pair is A-C-E followed by C-E-G, and the pairs continue up the scale to finish with D-F-A paired with F-A-C. Group each pair of triads as a single gesture so the combined shape sounds like one musical idea rather than two drills.',
    84, singleEvents(triadPairSequence(gMixo, [0,2,4,5,7,9,10]), '8'), ROOTS[7].pc,
    'Each pair played as one gesture at the target tempo with both triads clearly heard.',
    {name:'Jack Gardiner on YouTube', url:'https://www.youtube.com/watch?v=Y5O07pd08sU'}, null, qualityKeySignature(gMixo, 'mixolydian'));
  // --- Jack Gardiner: sweep economy rake arpeggio ---
  var sweepShape = [[6,5,3],[5,3,1],[4,2,1],[3,0,0],[2,1,1],[1,0,0]];
  var sweepDown = sweepShape.slice().reverse();
  evs = [];
  [sweepShape, sweepDown, sweepShape, sweepDown].forEach(function(shape){
    shape.forEach(function(n){ evs.push(fretEvent(n[0], n[1], n[2])); });
  });
  addExercise('creators', 'Jack Gardiner sweep economy rake arpeggio',
    'Am7 swept across all six strings and back, twice',
    'Play one note on each string, starting on string 6 at fret 5 and ending on string 1 at fret 0, which gives A-C-E-G-C-E. Sweep down across the strings with a single flat downstroke motion, letting the pick rake lightly across the strings instead of stopping and restarting on each string. Plant the fretting fingers for the whole shape before you start. At the top, reverse direction with an upstroke sweep so the pick keeps moving in the same direction as the string crossing, which is the economy motion Jack Gardiner describes. Repeat the up and down sweep twice. Start painfully slow with a relaxed wrist, since tension in the sweeping hand defeats the exercise.',
    72, evs, null,
    'Both sweeps smooth and even at the target tempo with one continuous pick motion per direction.',
    {name:'Jack Gardiner on YouTube', url:'https://www.youtube.com/watch?v=Gn6hKxi84U4'}, ['1-note-per-string']);
  // --- John Petrucci: string-skipping warm-up (Rock Discipline variation) ---
  evs = [];
  var skipUp = [6,4,5,3,4,2,3,1];
  skipUp.forEach(function(str){
    for (finger = 1; finger <= 4; finger++) evs.push(fretEvent(str, 4 + finger, finger));
  });
  skipUp.slice().reverse().forEach(function(str){
    for (finger = 4; finger >= 1; finger--) evs.push(fretEvent(str, 4 + finger, finger));
  });
  addExercise('creators', 'John Petrucci string-skipping warm-up',
    '1-2-3-4 skipping strings in fifth position',
    'Stay in fifth position on frets 5 to 8. Play fingers 1-2-3-4 on string 6, then on string 4, then on string 5, then string 3, then string 4 again, then string 2, then string 3 again, and finally string 1. Then reverse the string order and play 4-3-2-1 on each string back down to string 6. Learn the fretting pattern with downstrokes only first, and only add strict alternate picking once the left hand is secure. Use the smallest movement possible and stretch the fingers across the fretboard rather than reaching with the whole arm. Practice one string pair at a time before running the full pattern.',
    80, evs, null,
    'Full pattern with clean alternate picking at the target tempo and no excess movement.',
    {name:'Richards Guitar Studio on the John Petrucci Rock Discipline exercise', url:'https://www.richardsrockacademy.com/drill-46-john-petrucci-warm-up-exercise/'}, ['4-notes-per-string']);
  // --- JustinGuitar: one minute chord changes ---
  var aChord = rootNote(ROOTS[9], 40, 52, 45);
  var dChord = rootNote(ROOTS[2], 45, 54, 50);
  evs = [];
  for (i = 0; i < 8; i++){
    evs.push(chordEvent(aChord, CHORD_TONES.maj, 'q', 'A'));
    evs.push(chordEvent(dChord, CHORD_TONES.maj, 'q', 'D'));
  }
  addExercise('creators', 'JustinGuitar one minute chord changes',
    'A to D major, counting clean changes in 60 seconds',
    'Warm up with a few slow A to D changes first and make sure your fingers land in a good position. Then set a timer for 60 seconds and use the Start button on this card to time yourself. Strum A once, change to D and strum once, and keep alternating. Move all of your fingers together as one shape rather than one finger at a time, and land on the fingertips. Count only changes where every note rings clean, since a muted or buzzing change does not count. Write down your count when the minute ends and try to beat it next time.',
    60, evs, null,
    'A higher clean-change count in 60 seconds than your previous attempt.',
    {name:'JustinGuitar', url:'https://www.justinguitar.com/guitar-lessons/one-minute-changes-exercise-b1-110'});
}
buildFingerExercises();
buildScaleExercises();
buildTriadExercises();
buildArpeggioExercises();
buildCompingProgressions();
buildVoicingTransitionExercises();
buildStrummingExercises();
buildDrop2Exercises();
buildLineExercises();
buildCreatorExercises();
buildAlDiMeolaExercises();
EXERCISES.forEach(function(ex, i){ ex._idx = i; });

// --- Lessons (the single Al Di Meola and Bob Aslanian plan, book pages 12 to 22) ---
// Step texts below are short summaries of the printed Lesson steps, transcribed
// from the book by OCR and rewritten in this app's words. Each step lists the exercise
// titles that carry it out here. Steps that point at another book (the Bugs Bower rhythm
// books, Classical Studies for Pick-Style Guitar, Melodic Rhythms by William Leavitt)
// keep their text and carry no exercise, because their pages are not in this app.
// keep their text and carry no exercise, because their pages are not in this app.
var ADM_FAMILY_NAMES = [
  ['G', 'Gmaj7', 'G7', 'Gmaj6'],
  ['Gm', 'Gm(maj7)', 'Gm7', 'Gm6'],
  ['Gmaj7', 'Gmaj9', 'Gm9', 'G6/9'],
  ['G7', 'G9', 'G7(b9)', 'G7(#9)'],
  ['G7', 'Gdim'],
  ['G7', 'G7(b5)', 'G7(#5)'],
  ['Gmaj7', 'Gmaj7(#5)', 'Gmaj7(b5)', 'Gm7(b5)'],
  ['G7', 'G7sus4', 'Gm11', 'G9(+11)'],
  ['G7', 'G13', 'G13(b9)', 'G13(#9)']
];
function admFamilyTitles(formLabel){
  return ADM_FAMILY_NAMES.map(function(names){ return 'Al Di Meola Form ' + formLabel + ' ' + names.join(' ') + ' switching'; });
}
var ADM_WARMUP_TITLES = [
  'Al Di Meola A major warm-up, two octaves',
  'Al Di Meola A major warm-up in eighth-note triplets',
  'Al Di Meola A major warm-up in sixteenths',
  'Al Di Meola A major broken thirds, two octaves'
];
function lessonStep(label, text, titles){ return {label: label, text: text, titles: titles || []}; }
// The book numbers the nine chord families as Steps 1 to 9 in every lesson (one
// family per step, on book pages 24, 26, ..., 40), so each family is its own step here
// rather than one grouped step. guideText carries the form-specific guide-note
// instruction that follows the family instruction in every step.
var ADM_FAMILY_PAGES = [24, 26, 28, 30, 32, 34, 36, 38, 40];
var ADM_FAMILY_NOTES = [
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.',
  'There is only one switch in this family, from %R%7 to %R%dim. Any note in a diminished chord may be considered the root, the book keeps the root as the lowest note, and diminished chords repeat every four frets.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position. Note that %R%m7(b5) belongs to this major-root family in the book.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position. The book also writes the sus4 forms as minor 11 forms (%R%7sus4 or %R%m11, %R%9sus4 or %R%11), so hear the sus4 name and the m11 name as two names for the same grip.',
  'Strum each chord four times with a simple down strum and switch smoothly from chord to chord without shifting the hand position.'
];
function admFormGuideText(formLabel){
  var pos = ADM_FORM_ROOTPOS[formLabel];
  var printedRoot = ADM_FORM_ROOTS[formLabel];
  var fretWords = {1: 'first', 2: 'second', 3: 'third', 4: 'fourth', 5: 'fifth', 6: 'sixth', 7: 'seventh'};
  var formText = formLabel === 'I'
    ? 'Form I is the E form with its root on string 6 (the book prints G at the third fret of string 6).'
    : 'Form ' + formLabel + ' has its root on string ' + pos[0] + ' (the book prints ' + printedRoot + ' at the ' + fretWords[pos[1] + 1] + ' fret of string ' + pos[0] + ').';
  return formText + ' Once switching is smooth at ' + printedRoot + ', carry the same chords up one fret at a time through every position, naming each chord and fret before moving on.';
}
function admFamilySteps(formLabel){
  var guideText = admFormGuideText(formLabel);
  var printedRoot = ADM_FORM_ROOTS[formLabel];
  return ADM_FAMILY_NAMES.map(function(namesAtG, idx){
    var names = namesAtG.map(function(nm){ return printedRoot + nm.slice(1); });
    var title = 'Al Di Meola Form ' + formLabel + ' ' + names.join(' ') + ' switching';
    var text = 'Memorize the Form ' + formLabel + ' chords on book page ' + ADM_FAMILY_PAGES[idx] + ' at ' + printedRoot + ': ' + names.join(', ') + '. ' + ADM_FAMILY_NOTES[idx].replace(/%R%/g, printedRoot) + ' ' + guideText;
    return lessonStep('Step ' + (idx + 1), text, [title]);
  });
}
var LESSONS = [
  {
    id: 'lesson-one', title: 'Lesson One',
    focus: 'Form I chords in every position, Jazz Chord Studies I exercise I, 12-bar blues patterns I to III, the A major warm-up and the A major and A minor arpeggios.',
    steps: admFamilySteps('I').concat([
      lessonStep('Step 10', 'Memorize Jazz Chord Exercise Studies I, exercise I (book page 80), then practice it in other positions the same way, moving up one fret at a time.', ['Al Di Meola Jazz Chord Studies I exercise 1']),
      lessonStep('Step 11', 'Read the introduction to the 12-bar blues section (book page 84), then memorize patterns I, II and III (book page 85) and practice each pattern in other positions.', ['Al Di Meola 12-bar blues pattern I', 'Al Di Meola 12-bar blues pattern II', 'Al Di Meola 12-bar blues pattern III']),
      lessonStep('Step 12', 'Read the Scale Section introduction (book page 42), then memorize the A major scale fingerings A and B over two octaves (book page 43). Practice them in the rhythmic patterns on book page 46 (eighth notes, eighth-note triplets, sixteenth notes and broken thirds), slowly at first, reading the notes and knowing where each note sits on the fingerboard. Then carry fingerings A and B through other positions on the sixth-string root.', ADM_WARMUP_TITLES),
      lessonStep('Step 13', 'Read the Arpeggio Section introduction (book page 62), then memorize the A major and A minor arpeggio fingerings A, B and C (book page 63) ascending and descending in smooth eighth notes, and carry them through every sixth-string-root position.', ['Al Di Meola Form I A arpeggio fingerings'])
    ]),
  },
  {
    id: 'lesson-two', title: 'Lesson Two',
    focus: 'Form II chords on the fifth-string root, Jazz Chord Studies I exercises II to V, blues patterns IV and V, A major fingerings C and D, and the A major 7 and A minor-major 7 arpeggios.',
    steps: admFamilySteps('II').concat([
      lessonStep('Step 10', 'Practice Jazz Chord Exercise Studies I, exercises II, III, IV and V (book page 80), with a simple down strum on every beat so the chord changes stay smooth.', ['Al Di Meola Jazz Chord Studies I exercise 2', 'Al Di Meola Jazz Chord Studies I exercise 3', 'Al Di Meola Jazz Chord Studies I exercise 4', 'Al Di Meola Jazz Chord Studies I exercise 5']),
      lessonStep('Step 11', 'Memorize 12-bar blues patterns IV and V (book page 86), then memorize both patterns in other positions.', ['Al Di Meola 12-bar blues pattern IV', 'Al Di Meola 12-bar blues pattern V']),
      lessonStep('Step 12', 'Memorize A major scale fingerings C and D (book page 43). Practice all four fingerings A to D ascending and descending in eighth notes, eighth-note triplets, broken thirds and sixteenth notes, and work the position exercises on book pages 48 and 49.', ADM_WARMUP_TITLES),
      lessonStep('Step 13', 'Memorize the A major 7 and A minor-major 7 arpeggio fingerings A, B, C and Form I (book page 63) in every position, ascending and descending in eighth notes.', ['Al Di Meola Form I A arpeggio fingerings'])
    ]),
  },
  {
    id: 'lesson-three', title: 'Lesson Three',
    focus: 'Form III chords, Jazz Chord Studies I exercises VI and VII, blues patterns VI and VII, A major fingering E, and Form I arpeggio studies 1 to 3.',
    steps: admFamilySteps('III').concat([
      lessonStep('Step 10', 'Memorize Jazz Chord Exercise Studies I, exercises VI and VII (book page 81).', ['Al Di Meola Jazz Chord Studies I exercise 6', 'Al Di Meola Jazz Chord Studies I exercise 7']),
      lessonStep('Step 11', 'Memorize 12-bar blues patterns VI and VII (book page 87) in every position.', ['Al Di Meola 12-bar blues pattern VI', 'Al Di Meola 12-bar blues pattern VII']),
      lessonStep('Step 12', 'Memorize A major scale fingering E, Form I (book page 44), following Step 12 of Lesson Two.', ADM_WARMUP_TITLES),
      lessonStep('Step 13', 'Memorize the A7 and Am7 arpeggio fingerings A, B and C (book page 63) in every position. Then practice Form I Arpeggio Studies I, exercises A, B and C (book page 65) in all positions, ascending and descending as written.', ['Al Di Meola Form I A arpeggio fingerings', 'Al Di Meola arpeggio study 1 in F'])
    ]),
  },
  {
    id: 'lesson-four', title: 'Lesson Four',
    focus: 'Form IV chords, Jazz Chord Studies I exercises VIII to X, sight-reading from the Bugs Bower rhythm books, blues pattern VIII and Ritmo De La Noche, and Form I arpeggio studies 2 and 3.',
    steps: admFamilySteps('IV').concat([
      lessonStep('Step 10', 'Memorize Jazz Chord Exercise Studies I, exercises VIII, IX and X (book page 81).', ['Al Di Meola Jazz Chord Studies I exercise 8', 'Al Di Meola Jazz Chord Studies I exercise 9', 'Al Di Meola Jazz Chord Studies I exercise 10']),
      lessonStep('Step 11', 'Sight-reading stage from another book: take Bugs Bower Rhythm Book Volumes I and II and sight-read the exercises on the first four pages in the various positions. Do not memorize these exercises. Choose the position first, count the rhythm without playing, then play slowly and raise the tempo gradually. Run each eight-bar exercise three or four times a night.', []),
      lessonStep('Step 12', 'Memorize 12-bar blues pattern VIII (book page 88) in every position. Then learn the chord changes to Ritmo De La Noche (book page 92), transpose them to other positions, and only then read the melody. Learn to read every tune in several positions, and review note reading in a beginner book if reading is weak.', ['Al Di Meola 12-bar blues pattern VIII', 'Al Di Meola Ritmo De La Noche opening chords']),
      lessonStep('Step 13', 'Memorize the D major and D minor Form II arpeggio fingerings A, B and C (book page 70) ascending and descending in every position.', ['Al Di Meola Form II D arpeggio fingerings']),
      lessonStep('Step 14', 'Memorize the A7(b5) and Am7(b5) Form I arpeggio fingerings A, B and C (book page 64) in every position. Then work Form I Arpeggio Studies II and III (book pages 66 and 67).', ['Al Di Meola Form I A arpeggio fingerings', 'Al Di Meola arpeggio study 2 in F', 'Al Di Meola arpeggio study 3 in F'])
    ]),
  },
  {
    id: 'lesson-five', title: 'Lesson Five',
    focus: 'Form V chords, two tunes (Dinner Music Of The Gods and Al Di\'s Dream Theme), Jazz Chord Studies II exercises I and II, classical sight-reading, pure minor scales, and Form I arpeggio studies 4 and 5.',
    steps: admFamilySteps('V').concat([
      lessonStep('Step 10', 'Work out both the chords and the melody of Dinner Music Of The Gods (book page 95) and Al Di\'s Dream Theme (book page 100), in different positions.', ['Al Di Meola Dinner Music Of The Gods opening chords', "Al Di Meola Al Di's Dream Theme opening chords"]),
      lessonStep('Step 11', 'Memorize Jazz Chord Studies II, exercises I and II (book page 82).', ['Al Di Meola Jazz Chord Studies II exercise 1', 'Al Di Meola Jazz Chord Studies II exercise 2']),
      lessonStep('Step 12', 'Sight-reading stage from another book: practice the next six pages of the Bugs Bower rhythm books.', []),
      lessonStep('Step 13', 'Reading stage from another book: take Classical Studies for Pick-Style Guitar and begin the first piece, Caprice. Go slowly, master each piece one at a time, and set no time limit.', []),
      lessonStep('Step 14', 'Memorize the pure minor scale fingerings, Form I in A minor and Form II in D minor (book pages 52 and 53), in every position, ascending and descending in eighth notes, eighth-note triplets, broken thirds and sixteenth notes.', ['A natural minor', 'D natural minor']),
      lessonStep('Step 15', 'Memorize the A7(#5) and Adim7 Form I arpeggio fingerings (book page 64). Then practice Form I Arpeggio Studies 4 and 5 (book pages 68 and 69), all three exercises on each sheet, in every position.', ['Al Di Meola Form I A arpeggio fingerings', 'Al Di Meola arpeggio study 4 in F', 'Al Di Meola arpeggio study 5 in F'])
    ]),
  },
  {
    id: 'lesson-six', title: 'Lesson Six',
    focus: 'Form VI chords, blues patterns IX and X, Jazz Chord Studies II exercises III and IV, sight-reading and Melodic Rhythms stages, harmonic minor scales, and Form I arpeggio studies 6 and 7.',
    steps: admFamilySteps('VI').concat([
      lessonStep('Step 10', 'Memorize the chords to 12-bar blues patterns IX and X (book page 89) in every position.', ['Al Di Meola 12-bar blues pattern IX', 'Al Di Meola 12-bar blues pattern X']),
      lessonStep('Step 11', 'Memorize Jazz Chord Studies II, exercises III and IV (book page 82).', ['Al Di Meola Jazz Chord Studies II exercise 3', 'Al Di Meola Jazz Chord Studies II exercise 4']),
      lessonStep('Step 12', 'Sight-reading stage from another book: practice the next six pages of the Bugs Bower books, then six to eight pages every two weeks.', []),
      lessonStep('Step 13', 'Reading stage from another book: take Melodic Rhythms by William Leavitt and practice the chords and melodies of the first three exercises (chord progressions, turnarounds and sight-reading), then average four exercises per two-week period.', []),
      lessonStep('Step 14', 'Memorize the harmonic minor scale fingerings, Form I in A minor and Form II in D minor (book pages 54 and 55).', ['A harmonic minor', 'D harmonic minor']),
      lessonStep('Step 15', 'Memorize the A major 6 and A minor 6 Form I arpeggio fingerings (book page 64). Then memorize Form I Arpeggio Studies 6 and 7 (book page 69).', ['Al Di Meola Form I A arpeggio fingerings', 'Al Di Meola arpeggio study 6 in F', 'Al Di Meola arpeggio study 7 in F'])
    ]),
  },
  {
    id: 'lesson-seven', title: 'Lesson Seven',
    focus: 'Form VII chords, blues pattern XI, Jazz Chord Studies II exercises V and VI, jazz melodic minor scales, and the D major 7 and D minor-major 7 Form II arpeggios.',
    steps: admFamilySteps('VII').concat([
      lessonStep('Step 10', 'Memorize 12-bar blues pattern XI (book page 90) in every position.', ['Al Di Meola 12-bar blues pattern XI']),
      lessonStep('Step 11', 'Memorize Jazz Chord Studies II, exercises V and VI (book page 82).', ['Al Di Meola Jazz Chord Studies II exercise 5', 'Al Di Meola Jazz Chord Studies II exercise 6']),
      lessonStep('Step 12', 'Memorize the jazz melodic minor scale fingerings in A and in D (book pages 56 and 57).', ['A jazz melodic minor', 'D jazz melodic minor']),
      lessonStep('Step 13', 'Memorize the D major 7 and D minor-major 7 Form II arpeggio fingerings (book page 70) in all positions.', ['Al Di Meola Form II D arpeggio fingerings'])
    ]),
  },
  {
    id: 'lesson-eight', title: 'Lesson Eight',
    focus: 'Form VIII chords, Lady Of Rome Sister Of Brazil, Jazz Chord Studies II exercises VII and VIII, the modes, and Form II arpeggio studies 1 to 3.',
    steps: admFamilySteps('VIII').concat([
      lessonStep('Step 10', 'Practice the chords and melody of Lady Of Rome, Sister Of Brazil from the tune section, in different positions.', ['Al Di Meola Lady Of Rome, Sister Of Brazil opening chords']),
      lessonStep('Step 11', 'Memorize Jazz Chord Studies II, exercises VII and VIII (book page 83).', ['Al Di Meola Jazz Chord Studies II exercise 7', 'Al Di Meola Jazz Chord Studies II exercise 8']),
      lessonStep('Step 12', 'Memorize the modes (book page 50) and read the footnote on book page 51 explaining how the modes are built. Modes are major-scale forms that all share the same key signature: for example D Dorian is the C major scale starting on D, while D major itself has two sharps.', ['A major scale', 'B Dorian', 'C# Phrygian', 'D Lydian', 'E Mixolydian', 'F# natural minor', 'Ab Locrian']),
      lessonStep('Step 13', 'Memorize the D7, Dm7, D7(b5) and Dm7(b5) Form II arpeggio fingerings (book pages 70 and 71) in every position. Then practice Form II Arpeggio Studies 1, 2 and 3, exercises A, B and C (book pages 72, 73 and 74).', ['Al Di Meola Form II D arpeggio fingerings', 'Al Di Meola Form II arpeggio study 1 in Bb', 'Al Di Meola Form II arpeggio study 2 in Bb', 'Al Di Meola Form II arpeggio study 3 in Bb'])
    ]),
  },
  {
    id: 'lesson-nine', title: 'Lesson Nine',
    focus: 'Form IX chords, blues pattern XII, Jazz Chord Studies II exercises IX and X, the pentatonic scales and blues improvisation, and Form II arpeggio studies 4 and 5.',
    steps: admFamilySteps('IX').concat([
      lessonStep('Step 10', 'Memorize the chords to 12-bar blues pattern XII (book page 90) in other positions.', ['Al Di Meola 12-bar blues pattern XII']),
      lessonStep('Step 11', 'Memorize Jazz Chord Studies II, exercises IX and X (book page 83). If chords or melodies from earlier tunes are still hard, go back and review those sections.', ['Al Di Meola Jazz Chord Studies II exercise 9', 'Al Di Meola Jazz Chord Studies II exercise 10']),
      lessonStep('Step 12', 'Memorize all the pentatonic scale fingerings (book page 47), including the major, minor, chromatic minor and funky minor pentatonics. The minor, chromatic and funky minor pentatonics are the rock and blues improvisation scales: one minor pentatonic scale can sound right over a whole 12-bar blues, for example a G funky minor pentatonic over G7, C7 and D9 in blues pattern II. You do not have to play the whole scale. Afterwards, play blues patterns II, III and IV and listen for where those three scales fit the changes.', ['A pentatonics', 'Al Di Meola A funky minor pentatonic', 'Al Di Meola A chromatic minor pentatonic', 'Al Di Meola 12-bar blues pattern II', 'Al Di Meola 12-bar blues pattern III', 'Al Di Meola 12-bar blues pattern IV']),
      lessonStep('Step 13', 'Memorize the D7(#5), Ddim7, D major 7 and Dm6 Form II arpeggio fingerings (book page 71) ascending and descending in every position.', ['Al Di Meola Form II D arpeggio fingerings']),
      lessonStep('Step 14', 'Practice Form II Arpeggio Studies 4 and 5 (book page 75).', ['Al Di Meola Form II arpeggio study 4 in Bb', 'Al Di Meola Form II arpeggio study 5 in Bb'])
    ]),
  },
  {
    id: 'lesson-ten', title: 'Lesson Ten',
    focus: 'Form X chords, Jazz Chord Studies II exercises XI and XII, blues pattern XIII, diminished and whole-tone scales, Form II arpeggio studies 6 and 7, and improvising from the Master Guides.',
    steps: admFamilySteps('X').concat([
      lessonStep('Step 10', 'Memorize Jazz Chord Studies II, exercises XI and XII (book page 83).', ['Al Di Meola Jazz Chord Studies II exercise 11', 'Al Di Meola Jazz Chord Studies II exercise 12']),
      lessonStep('Step 11', 'Memorize the chords to 12-bar blues pattern XIII (book page 91).', ['Al Di Meola 12-bar blues pattern XIII']),
      lessonStep('Step 12', 'Memorize all the diminished scale fingerings (book pages 58 and 59), whole-half and half-whole.', ['Al Di Meola A whole-half diminished scale', 'Al Di Meola D whole-half diminished scale', 'Al Di Meola A half-whole diminished scale', 'Al Di Meola D half-whole diminished scale']),
      lessonStep('Step 13', 'Memorize the whole-tone scale fingerings (book pages 60 and 61). Remember that any note in a whole-tone scale may be considered the root, and work the fingerings in eighth notes, eighth-note triplets, broken thirds and sixteenth notes.', ['Al Di Meola A whole-tone scale', 'Al Di Meola D whole-tone scale']),
      lessonStep('Step 14', 'Complete Form II Arpeggio Studies 6 and 7 (book pages 77 and 78).', ['Al Di Meola Form II arpeggio study 6 in Bb', 'Al Di Meola Form II arpeggio study 7 in Bb']),
      lessonStep('Step 15', 'Go back to the first tune in the tune section and work from the Master Guide charts for chord/scale relationships (book page 106) and chord/arpeggio relationships (book page 108). Start improvising over the basic chords, first with scales and modes, then with arpeggios. When that tune feels comfortable, pick the next tune, and do the same work over a 12-bar blues pattern.', ['Al Di Meola Ritmo De La Noche opening chords', 'Al Di Meola Dinner Music Of The Gods opening chords', "Al Di Meola Al Di's Dream Theme opening chords", 'Al Di Meola Lady Of Rome, Sister Of Brazil opening chords', 'Al Di Meola 12-bar blues pattern I'])
    ]),
  }
];
function lessonById(id){
  for (var i = 0; i < LESSONS.length; i++) if (LESSONS[i].id === id) return LESSONS[i];
  return null;
}
// Flattened exercises for one lesson, in step order, with the step that owns each
// exercise so the overlay can show the instruction beside the staff.
function lessonExercises(lesson){
  var seen = {}, items = [];
  lesson.steps.forEach(function(step){
    (step.titles || []).forEach(function(title){
      var ex = null;
      for (var i = 0; i < EXERCISES.length; i++) if (EXERCISES[i].title === title){ ex = EXERCISES[i]; break; }
      if (ex && !seen[ex.id]){ seen[ex.id] = true; items.push({exercise: ex, step: step}); }
    });
  });
  return items;
}

// --- Fingering solver ---
// Single notes: dynamic programming over (string, fret) candidates, minimising
// hand movement. Chords: enumerate monotonic string assignments and score span.
function computeFingerings(ex){
  if (ex._fingerings) return ex._fingerings;
  var result = new Array(ex.events.length);
  var prevAvgFret = null;
  var segment = []; // indices of consecutive single-note events
  function flushSegment(){
    if (!segment.length) return;
    var candidates = segment.map(function(evIdx){
      var ev = ex.events[evIdx];
      var n = ev.notes[0];
      var list = [];
      for (var s = 1; s <= 6; s++){
        var f = n.m - STRING_OPEN[s];
        if (f >= 0 && f <= 17) list.push({s:s, f:f});
      }
      if (ev.fingering && ev.fingering.length){
        var allowed = ev.fingering;
        list = list.filter(function(c){
          return allowed.some(function(a){ return a.s === c.s && a.f === c.f; });
        });
        if (!list.length) list = allowed.slice();
      }
      if (!list.length){ // defensive: clamp to the nearest string so a bad pitch can never crash the solver
        var nearest = 6, nd = 1e9;
        for (var s2 = 1; s2 <= 6; s2++){ var dd = Math.abs(n.m - STRING_OPEN[s2]); if (dd < nd){ nd = dd; nearest = s2; } }
        list = [{s: nearest, f: Math.max(0, Math.min(17, n.m - STRING_OPEN[nearest]))}];
      }
      return list;
    });
    function posCost(c){
      return Math.abs(c.f - 7) * 0.3 + (c.f === 0 ? 3 : 0) + (c.f > 12 ? (c.f - 12) * 2 : 0);
    }
    // DP: first row is seeded with the starting-position cost, later rows relax fully.
    var dp = candidates.map(function(list, rowIdx){
      return list.map(function(c){
        if (rowIdx === 0) return {cost: posCost(c), prev: -1};
        return {cost: Infinity, prev: -1};
      });
    });
    for (var i = 1; i < candidates.length; i++){
      candidates[i].forEach(function(c, ci){
        candidates[i-1].forEach(function(p, pi){
          var move = Math.abs(c.f - p.f) * 2.5 + (c.s !== p.s ? 0.3 + Math.abs(c.s - p.s) * 0.5 : 0) + posCost(c);
          var total = dp[i-1][pi].cost + move;
          if (total < dp[i][ci].cost){ dp[i][ci].cost = total; dp[i][ci].prev = pi; }
        });
      });
    }
    var lastRow = dp[dp.length - 1];
    var bestIdx = 0;
    lastRow.forEach(function(cell, ci){ if (cell.cost < lastRow[bestIdx].cost) bestIdx = ci; });
    var path = new Array(segment.length);
    for (var k = segment.length - 1; k >= 0; k--){
      path[k] = candidates[k][bestIdx];
      bestIdx = dp[k][bestIdx].prev;
    }
    path.forEach(function(c, k){
      var ev = ex.events[segment[k]];
      var finger = null;
      if (ev.fingering && ev.fingering.length) finger = ev.fingering[0].finger;
      if (finger === null){
        if (c.f === 0) finger = 0;
        else {
          var lo = c.f;
          for (var w = Math.max(0, k-4); w <= Math.min(path.length - 1, k+4); w++){
            if (path[w].f > 0) lo = Math.min(lo, path[w].f);
          }
          finger = Math.min(4, Math.max(1, c.f - lo + 1));
        }
      }
      result[segment[k]] = [{s:c.s, f:c.f, finger:finger}];
    });
    prevAvgFret = path[path.length - 1].f;
    segment = [];
  }
  function chordAssignment(ev){
    // A pinned grip (from the book chord-form diagrams) fixes string and fret per note.
    if (ev.fingering && ev.fingering.length === ev.notes.length){
      var pinned = ev.notes.map(function(n, i){ return {n: n, s: ev.fingering[i].s, f: ev.fingering[i].f}; });
      pinned.sort(function(a,b){ return a.n.m - b.n.m; });
      return {combo: pinned.map(function(p){ return p.s; }), frets: pinned.map(function(p){ return p.f; }), notes: pinned.map(function(p){ return p.n; })};
    }
    // Search octave placements per tone plus monotonic string assignments, keeping the
    // best playable voicing. Close position within one octave is often unplayable on
    // guitar (string open pitches get in the way), so upper tones may move up an octave.
    var baseNotes = ev.notes.slice();
    var sortedBase = baseNotes.slice().sort(function(a,b){ return a.m - b.m; });
    var bassNote = sortedBase[0];
    var strings = [6,5,4,3,2,1];
    var stringCombos = [];
    (function choose(start, picked){
      if (picked.length === baseNotes.length){ stringCombos.push(picked.slice()); return; }
      for (var i = start; i < strings.length; i++){ picked.push(strings[i]); choose(i+1, picked); picked.pop(); }
    })(0, []);
    var octaveOptions = baseNotes.map(function(n){
      if (ev.bassString && n === bassNote) return [0];
      var opts = [0];
      if (n.m + 12 <= 76) opts.push(1);
      if (!ev.bassString && n.m - 12 >= 40) opts.push(-1);
      return opts;
    });
    var best = null, bestScore = 1e18;
    var fallbackBest = null, fallbackScore = 1e18;
    var spanBest = null, spanScore = 1e18;
    var barreBest = null, barreScore = 1e18;
    var chosen = new Array(baseNotes.length);
    (function tryOctaves(idx){
      if (idx === baseNotes.length){
        var shifted = baseNotes.map(function(n, i){
          return chosen[i] === 0 ? n : {l:n.l, a:n.a, o:n.o + chosen[i], m:n.m + 12*chosen[i]};
        });
        var notes = shifted.slice().sort(function(a,b){ return a.m - b.m; });
        // A pinned inversion keeps its bass tone lowest, so the chord stays in that inversion.
        // Any tone may still move an octave, bass tone included, since close position at
        // the written register is often unplayable in one hand position.
        if (ev.pinNotes && (notes[0].l !== bassNote.l || notes[0].a !== bassNote.a)) return;
        for (var q = 1; q < notes.length; q++) if (notes[q].m === notes[q-1].m) return;
        var raised = chosen.reduce(function(a,b){ return a + b; }, 0);
        var spreadPenalty = (notes[notes.length-1].m - notes[0].m) * 0.25 + raised * 0.5;
        stringCombos.forEach(function(combo){
          if (ev.bassString && combo[0] !== ev.bassString) return;
          var frets = combo.map(function(s, i){ return notes[i].m - STRING_OPEN[s]; });
          if (frets.some(function(f){ return f < 0 || f > 17; })) return;
          var nonzero = frets.filter(function(f){ return f > 0; });
          var span = nonzero.length > 1 ? Math.max.apply(null, nonzero) - Math.min.apply(null, nonzero) : 0;
          var avg = nonzero.length ? nonzero.reduce(function(a,b){ return a+b; }, 0)/nonzero.length : 0;
          var score = span * 3 + Math.max(0, span - 4) * 6 + Math.abs(avg - 6) * 0.3 + spreadPenalty;
          var gaps = 0;
          for (var i = 1; i < combo.length; i++) gaps += (combo[i-1] - combo[i] - 1);
          score += gaps * 2;
          var opens = frets.filter(function(f){ return f === 0; }).length;
          frets.forEach(function(f){ if (f === 0) score += (ev.openPenalty || 1.2); });
          if (opens && nonzero.length && Math.max.apply(null, nonzero) > 5) score += 3;
          if (!ev.bassString && combo[0] !== 6 && combo[0] !== 5) score += 6;
          if (!ev.pinNotes && ev.rootL !== undefined && (notes[0].l !== ev.rootL || notes[0].a !== ev.rootA)) score += 6;
          if (prevAvgFret !== null) score += Math.abs(avg - prevAvgFret) * 1.2;
          if (score < fallbackScore){ fallbackScore = score; fallbackBest = {combo: combo.slice(), frets: frets.slice(), notes: notes}; }
          // Separated runs at one fret take separate fingers, so no finger ever covers
          // strings with another string between them. Count those runs against the four fingers.
          var fretStrings = {};
          combo.forEach(function(s, i){
            if (frets[i] > 0) (fretStrings[frets[i]] = fretStrings[frets[i]] || []).push(s);
          });
          var fingerRuns = 0;
          Object.keys(fretStrings).forEach(function(fretKey){
            var group = fretStrings[fretKey];
            fingerRuns++;
            for (var gi = 1; gi < group.length; gi++) if (group[gi-1] - group[gi] > 1) fingerRuns++;
          });
          var barreGap = fingerRuns > 4;
          // A grip spanning more than three frets cannot be fingered in one hand position.
          if (span > 3 && barreGap) return;
          if (barreGap && score < spanScore){ spanScore = score; spanBest = {combo: combo.slice(), frets: frets.slice(), notes: notes}; }
          if (span > 3 && score < barreScore){ barreScore = score; barreBest = {combo: combo.slice(), frets: frets.slice(), notes: notes}; }
          if (span > 3 || barreGap) return;
          if (score < bestScore){ bestScore = score; best = {combo: combo.slice(), frets: frets.slice(), notes: notes}; }
        });
        return;
      }
      octaveOptions[idx].forEach(function(opt){ chosen[idx] = opt; tryOctaves(idx + 1); });
    })(0);
    return best || spanBest || barreBest || fallbackBest;
  }
  ex.events.forEach(function(ev, idx){
    if (!ev.notes.length){ flushSegment(); result[idx] = []; return; }
    if (ev.notes.length === 1){ segment.push(idx); return; }
    flushSegment();
    var sorted = ev.notes.slice().sort(function(a,b){ return a.m - b.m; });
    var assign = chordAssignment(ev);
    if (!assign){ result[idx] = sorted.map(function(){ return {s:1, f:0, finger:0}; }); return; }
    ev.notes = assign.notes.slice();
    var fretOrder = assign.frets.map(function(x, i){ return i; }).sort(function(a,b){
      return assign.frets[a] - assign.frets[b] || assign.combo[a] - assign.combo[b];
    });
    var fingerOf = {};
    var bookPinned = ev.fingering && ev.fingering.length === ev.notes.length;
    if (bookPinned){
      // Book grips are barre shapes, so one finger stays across a fret unless a string between
      // its notes is unplayed or played lower, where the finger would fret that string too.
      var fingerCounter = 0;
      var prevFret = null;
      var prevString = null;
      fretOrder.forEach(function(noteIdx){
        var f = assign.frets[noteIdx];
        if (f === 0){ fingerOf[noteIdx] = 0; return; }
        if (prevFret === null || f !== prevFret){
          fingerCounter++;
        } else {
          var loString = Math.min(prevString, assign.combo[noteIdx]);
          var hiString = Math.max(prevString, assign.combo[noteIdx]);
          for (var midString = loString + 1; midString < hiString; midString++){
            var midIdx = assign.combo.indexOf(midString);
            if (midIdx < 0 || assign.frets[midIdx] <= f){ fingerCounter++; break; }
          }
        }
        fingerOf[noteIdx] = Math.min(4, fingerCounter);
        prevFret = f;
        prevString = assign.combo[noteIdx];
      });
    } else {
      // Separated runs at the same fret take separate fingers, so no finger covers
      // strings with another string between them.
      var fingerCounter = 0;
      var prevFret = null;
      var prevString = null;
      fretOrder.forEach(function(noteIdx){
        var f = assign.frets[noteIdx];
        if (f === 0){ fingerOf[noteIdx] = 0; return; }
        if (prevFret === null || f !== prevFret || Math.abs(prevString - assign.combo[noteIdx]) > 1) fingerCounter++;
        fingerOf[noteIdx] = Math.min(4, fingerCounter);
        prevFret = f;
        prevString = assign.combo[noteIdx];
      });
    }
    result[idx] = assign.frets.map(function(f, i){
      return {s: assign.combo[i], f: f, finger: fingerOf[i]};
    });
    var nz = result[idx].filter(function(x){ return x.f > 0; });
    prevAvgFret = nz.length ? nz.reduce(function(a,x){ return a + x.f; }, 0)/nz.length : prevAvgFret;
  });
  flushSegment();
  ex._fingerings = result;
  return result;
}
// --- Notation rendering (VexFlow) ---
var DUR_BEATS = {'w':4, 'h':2, 'q':1, '8':0.5, '16':0.25, 'qr':1, 'hr':2, '8r':0.5, '16r':0.25};
// Natural width for one event at the rendered font size. Systems are
// justified to the sum of these widths (capped by the container), so a
// bar with only a couple of half notes is not stretched edge to edge.
function eventBeats(ev){
  var beats = DUR_BEATS[ev.dur] || 1;
  return ev.tupletGroup !== undefined ? 2 * beats / 3 : beats; // eighth-note triplet: 3 in the time of 2
}
function eventNaturalWidth(ev){
  var beats = eventBeats(ev);
  var wdt = beats <= 0.5 ? 64 : beats <= 1 ? 86 : beats <= 2 ? 120 : 152;
  if (ev.notes.length > 1) wdt += 20;
  if (ev.label) wdt += 12;
  return wdt;
}
function chunkSystems(events){
  var systems = [], current = [], beats = 0;
  events.forEach(function(ev){
    var b = eventBeats(ev);
    if (beats + b > 4 && current.length){ systems.push(current); current = []; beats = 0; }
    current.push(ev); beats += b;
    if (beats >= 4){ systems.push(current); current = []; beats = 0; }
  });
  if (current.length) systems.push(current);
  return systems;
}
function svgText(svg, x, y, text, size, weight, fill, anchor, className){
  var t = document.createElementNS('http://www.w3.org/2000/svg', 'text');
  t.setAttribute('x', x); t.setAttribute('y', y);
  t.setAttribute('font-size', size); t.setAttribute('font-weight', weight || 'normal');
  t.setAttribute('fill', fill); t.setAttribute('text-anchor', anchor || 'middle');
  t.setAttribute('font-family', 'monospace');
  if (className) t.setAttribute('class', className);
  t.textContent = text;
  svg.appendChild(t);
  return t;
}
// --- Chord diagrams ---
// A labelled chord event carries the grip the fingering solver assigns to
// that event, so a diagram opened from a chord name shows that exact grip,
// fingers included, rather than an invented voicing for the chord name.
var chordDiagramReturnFocus = null;
function chordGripForEvent(ex, eventIdx){
  if (!ex || eventIdx === null || eventIdx === undefined || eventIdx < 0 || eventIdx >= ex.events.length) return null;
  var grip = computeFingerings(ex)[eventIdx];
  if (!grip || !grip.length) return null;
  return {label: ex.events[eventIdx].label || '', grip: grip};
}
function chordEventIndexForName(ex, name){
  var found = -1;
  ex.events.forEach(function(ev, i){ if (found < 0 && ev.label === name) found = i; });
  if (found >= 0) return found;
  ex.events.forEach(function(ev, i){ if (found < 0 && ev.label && ev.label.indexOf(name + ' ') === 0) found = i; });
  return found;
}
var CHORD_NAME_RE = /\b[A-G](?:#|b)?(?:maj7|maj9|maj6|m7\(b5\)|m7\(#5\)|M7|M6|mM7|mmaj7|m\(maj7\)|m11|m9|m6|m7|dim7|dim|7\(b9\)|7\(#9\)|7\(b5\)|7\(#5\)|7sus4|9sus4|9\(\+11\)|13\(b9\)|13\(#9\)|13|7|9|6\/9|6|sus4|aug|maj|m)?(?:\/[A-G](?:#|b)?)?(?![A-Za-z0-9])/g;
function linkifyChordNames(el, ex){
  if (!el || !ex || el.children.length) return;
  var hasLabel = false;
  ex.events.forEach(function(ev){ if (ev.label) hasLabel = true; });
  if (!hasLabel) return;
  var text = el.textContent;
  var frag = document.createDocumentFragment();
  var last = 0;
  var match;
  CHORD_NAME_RE.lastIndex = 0;
  while ((match = CHORD_NAME_RE.exec(text)) !== null){
    var name = match[0];
    var idx = chordEventIndexForName(ex, name);
    if (idx < 0) continue;
    if (match.index > last) frag.appendChild(document.createTextNode(text.slice(last, match.index)));
    var btn = document.createElement('button');
    btn.type = 'button';
    btn.className = 'chord-name-link';
    btn.textContent = name;
    btn.setAttribute('aria-label', 'Show chord diagram for ' + name);
    btn.dataset.chordEvent = String(idx);
    btn.addEventListener('click', function(ev){
      ev.preventDefault();
      ev.stopPropagation();
      openChordDiagram(ex.id, parseInt(ev.currentTarget.dataset.chordEvent, 10));
    });
    btn.addEventListener('keydown', function(ev){ ev.stopPropagation(); });
    frag.appendChild(btn);
    last = match.index + name.length;
  }
  if (!last) return;
  if (last < text.length) frag.appendChild(document.createTextNode(text.slice(last)));
  el.textContent = '';
  el.appendChild(frag);
}
function chordDiagramDetail(grip){
  var parts = [];
  for (var s = 6; s >= 1; s--){
    var entry = null;
    grip.forEach(function(g){ if (g.s === s) entry = g; });
    parts.push(entry ? String(entry.f) : 'x');
  }
  return 'Strings 6 to 1: ' + parts.join('-');
}
function chordDiagramSvg(grip){
  var ns = 'http://www.w3.org/2000/svg';
  function el(tag, attrs, text){
    var node = document.createElementNS(ns, tag);
    Object.keys(attrs).forEach(function(k){ node.setAttribute(k, attrs[k]); });
    if (text !== undefined) node.textContent = text;
    return node;
  }
  function entryFor(stringNum){
    var found = null;
    grip.forEach(function(g){ if (g.s === stringNum) found = g; });
    return found;
  }
  var fretted = grip.filter(function(g){ return g.f > 0; }).map(function(g){ return g.f; });
  var hasOpen = grip.some(function(g){ return g.f === 0; });
  var minFret = fretted.length ? Math.min.apply(null, fretted) : 1;
  var maxFret = fretted.length ? Math.max.apply(null, fretted) : 4;
  var startFret = hasOpen ? 0 : minFret;
  var numRows = hasOpen ? Math.max(4, maxFret) : Math.max(4, maxFret - minFret + 1);
  var left = 46, spacingX = 30, top = 36, spacingY = 36;
  var width = left + 5 * spacingX + 20;
  var height = top + numRows * spacingY + 26;
  var svg = el('svg', {viewBox: '0 0 ' + width + ' ' + height, width: String(width), height: String(height), role: 'img'});
  var description = [];
  for (var sDesc = 6; sDesc >= 1; sDesc--){
    var descEntry = entryFor(sDesc);
    description.push(descEntry ? 'string ' + sDesc + ' fret ' + descEntry.f : 'string ' + sDesc + ' not played');
  }
  svg.appendChild(el('title', {}, 'Chord diagram: ' + description.join(', ')));
  for (var r = 0; r <= numRows; r++){
    var y = top + r * spacingY;
    svg.appendChild(el('line', {x1: left, x2: left + 5 * spacingX, y1: y, y2: y, stroke: '#eee', 'stroke-width': (r === 0 && startFret === 0) ? '5' : '1.5'}));
  }
  for (var si = 0; si < 6; si++){
    var sx = left + si * spacingX;
    svg.appendChild(el('line', {x1: sx, x2: sx, y1: top, y2: top + numRows * spacingY, stroke: '#eee', 'stroke-width': '1.5'}));
  }
  for (var row = 0; row < numRows; row++){
    svg.appendChild(el('text', {x: left - 10, y: top + row * spacingY + spacingY / 2 + 4, 'text-anchor': 'end', 'font-size': '12', 'font-family': 'monospace', fill: '#eee'}, String(startFret === 0 ? row + 1 : startFret + row)));
  }
  for (var s = 6; s >= 1; s--){
    var x = left + (6 - s) * spacingX;
    var entry = entryFor(s);
    var markerY = top - 14;
    if (!entry){
      svg.appendChild(el('line', {x1: x - 5, x2: x + 5, y1: markerY - 5, y2: markerY + 5, stroke: '#eee', 'stroke-width': '2'}));
      svg.appendChild(el('line', {x1: x - 5, x2: x + 5, y1: markerY + 5, y2: markerY - 5, stroke: '#eee', 'stroke-width': '2'}));
    } else if (entry.f === 0){
      svg.appendChild(el('circle', {cx: x, cy: markerY, r: '6', fill: 'none', stroke: '#eee', 'stroke-width': '2'}));
    } else {
      var fretRow = startFret === 0 ? entry.f - 1 : entry.f - startFret;
      var cy = top + fretRow * spacingY + spacingY / 2;
      svg.appendChild(el('circle', {cx: x, cy: cy, r: '11', fill: '#eee'}));
      if (entry.finger > 0) svg.appendChild(el('text', {x: x, y: cy + 4, 'text-anchor': 'middle', 'font-size': '12', 'font-weight': 'bold', 'font-family': 'monospace', fill: '#111'}, String(entry.finger)));
    }
    svg.appendChild(el('text', {x: x, y: height - 6, 'text-anchor': 'middle', 'font-size': '10', 'font-family': 'monospace', fill: '#eee'}, String(s)));
  }
  return svg;
}
function openChordDiagram(exId, eventIdx){
  var ex = exById(exId);
  var data = chordGripForEvent(ex, eventIdx);
  if (!data) return;
  chordDiagramReturnFocus = document.activeElement;
  document.getElementById('chord-diagram-title').textContent = data.label || 'Chord';
  document.getElementById('chord-diagram-detail').textContent = chordDiagramDetail(data.grip);
  var box = document.getElementById('chord-diagram-box');
  box.innerHTML = '';
  box.appendChild(chordDiagramSvg(data.grip));
  document.getElementById('chord-diagram-backdrop').hidden = false;
  document.getElementById('chord-diagram-close').focus();
}
function closeChordDiagram(){
  var backdrop = document.getElementById('chord-diagram-backdrop');
  if (!backdrop || backdrop.hidden) return;
  backdrop.hidden = true;
  if (chordDiagramReturnFocus && chordDiagramReturnFocus.focus) chordDiagramReturnFocus.focus();
  chordDiagramReturnFocus = null;
}
// Notation ink on the dark staff. Ledger lines keep an explicit #444 stroke
// in VexFlow output; styles.css restyles those paths to the same #eee.
var NOTATION_INK = '#eee';
function inked(el){
  if (el && el.setStyle) el.setStyle({fillStyle: NOTATION_INK, strokeStyle: NOTATION_INK});
  return el;
}
function renderNotation(container, ex, width, systemLimit){
  container.innerHTML = '';
  container._noteEls = {};
  if (typeof Vex === 'undefined' || !Vex.Flow){
    var fbEvents = systemLimit ? (chunkSystems(ex.events)[0] || []) : ex.events;
    var names = [];
    fbEvents.forEach(function(ev){ if (ev.notes.length) names.push(ev.notes.map(noteName).join(' ')); });
    var p = document.createElement('p');
    p.className = 'notation-fallback';
    p.textContent = names.join('   ');
    container.appendChild(p);
    return;
  }
  var VF = Vex.Flow;
  var showFingering = fingeringVisible(ex);
  var fins = computeFingerings(ex);
  var systems = chunkSystems(ex.events);
  var totalSystems = systems.length;
  if (systemLimit) systems = systems.slice(0, systemLimit);
  var eventIndex = 0;
  var eventGlobalIndex = ex.events.map(function(_, i){ return i; });
  systems.forEach(function(sysEvents){
    var sysDiv = document.createElement('div');
    container.appendChild(sysDiv);
    var renderer = new VF.Renderer(sysDiv, VF.Renderer.Backends.SVG);
    var w = Math.max(300, width || 340);
    // Size the SVG to the pitches and stems in this system. The treble bottom
    // line is written E4 (diatonic index 30; octave * 7 + letter, C = 0), at
    // y=106 when the stave y is 26, 5px per diatonic step. A fixed height cut
    // off every note below written middle C (y=116), the clef tail below the
    // bottom line, and stem-down chord stems past the lowest notehead.
    var bottomExtent = -Infinity, topExtent = Infinity;
    sysEvents.forEach(function(ev){
      if (!ev.notes.length) return;
      var dTop = -Infinity, dBot = Infinity;
      ev.notes.forEach(function(n){
        var d = (n.o + 1) * 7 + n.l;
        if (d > dTop) dTop = d;
        if (d < dBot) dBot = d;
      });
      var yTop = 106 - (dTop - 30) * 5;
      var yBot = 106 + (30 - dBot) * 5;
      // The stem direction VexFlow draws is not always the one set below:
      // beam generation flips it by the farthest note from the middle line
      // for wide chords. Allow a full stem length (35px) past the farthest
      // notehead in both directions.
      bottomExtent = Math.max(bottomExtent, yBot + 35);
      topExtent = Math.min(topExtent, yTop - 35);
    });
    if (!isFinite(bottomExtent)){ bottomExtent = 106; topExtent = 106; }
    var staveY = 26;
    if (topExtent < 8) staveY += 8 - topExtent;
    bottomExtent += staveY - 26;
    bottomExtent = Math.max(bottomExtent, staveY + 100); // clef tail below the bottom line
    var sysHeight = Math.max(118, Math.ceil(bottomExtent + 8));
    renderer.resize(w, sysHeight);
    var ctx = renderer.getContext();
    // Justify only to the width the notes naturally need, and end the
    // stave there, instead of spreading a sparse bar across the system.
    var naturalWidth = 0;
    sysEvents.forEach(function(ev){ naturalWidth += eventNaturalWidth(ev); });
    // Reserve room at the head of the stave for the clef, the key signature and its
    // sharps or flats, so the notes still end inside the stave width.
    var sig = ex.keySignature || null;
    var sigWidth = sig ? 16 + Math.abs(sig.fifths) * 11 : 0;
    var justifyWidth = Math.max(80, Math.min(w - 90 - sigWidth, Math.max(130, naturalWidth)));
    var stave = inked(new VF.Stave(6, staveY, justifyWidth + 78 + sigWidth));
    stave.addClef('treble');
    if (sig){
      try { stave.addKeySignature(sig.name); } catch(e){ sig = null; }
    }
    var isLast = systems.indexOf(sysEvents) === totalSystems - 1;
    if (isLast && VF.Barline) stave.setEndBarType(VF.Barline.type.END);
    stave.setContext(ctx).draw();
    var accState = {}; // written letter+octave -> accidental in force this measure
    var notes = [];
    var beams = [];
    var sysTickGi = [];
    sysEvents.forEach(function(ev){
      var gi = eventGlobalIndex[eventIndex++];
      sysTickGi.push(gi);
      if (!ev.notes.length){
        var rest = inked(new VF.StaveNote({keys:['b/4'], duration: ev.dur, clef:'treble'}));
        notes.push(rest);
        return;
      }
      var sorted = ev.notes.slice().sort(function(a,b){ return a.m - b.m; });
      var keys = sorted.map(writtenKey);
      var avgWritten = sorted.reduce(function(a,n){ return a + n.m + 12; }, 0)/sorted.length;
      var stemDir = avgWritten >= 83 ? -1 : 1; // written B4 = 71 is the middle line; stems down above it, adjusted below
      stemDir = avgWritten >= 71 ? -1 : 1;
      var sn = inked(new VF.StaveNote({keys: keys, duration: ev.dur, clef:'treble', auto_stem:false, stem_direction: stemDir}));
      sorted.forEach(function(n){
        var keyId = LETTERS[n.l] + (n.o + 1);
        // A note already sharpened or flattened by the key signature needs no printed
        // accidental unless an earlier note in this bar changed it.
        var sigAcc = sig && sig.accidentals.hasOwnProperty(n.l) ? sig.accidentals[n.l] : 0;
        var inForce = accState.hasOwnProperty(keyId) ? accState[keyId] : sigAcc;
        if (n.a !== inForce){
          var sym = n.a === 0 ? 'n' : accSymbol(n.a);
          if (sym) sn.addModifier(new VF.Accidental(sym), keys.indexOf(writtenKey(n)));
        }
        accState[keyId] = n.a;
      });
      notes.push(sn);
      sn._gi = gi;
      sn._sorted = sorted;
    });
    var voice = new VF.Voice({numBeats:4, beatValue:4}).setMode(VF.Voice.Mode.SOFT);
    voice.addTickables(notes);
    try { beams = VF.Beam.generateBeams(notes); } catch(e){ beams = []; }
    // Eighth-note triplets: bracket each group of three and beam them as one group,
    // replacing any generated beam that would split a triplet group.
    var tuplets = [];
    var tupletGroups = {};
    notes.forEach(function(sn){
      if (sn._gi === undefined) return;
      var gev = ex.events[sn._gi];
      if (gev.tupletGroup === undefined) return;
      (tupletGroups[gev.tupletGroup] = tupletGroups[gev.tupletGroup] || []).push(sn);
    });
    if (Object.keys(tupletGroups).length && VF.Tuplet){
      try {
        beams = beams.filter(function(beam){
          var ticks = beam.notes || beam.tickables || [];
          return !ticks.some(function(sn){ return sn._gi !== undefined && ex.events[sn._gi].tupletGroup !== undefined; });
        });
        Object.keys(tupletGroups).forEach(function(gid){
          var group = tupletGroups[gid];
          if (group.length !== 3) return;
          tuplets.push(inked(new VF.Tuplet(group, {num_notes: 3, notes_occupied: 2})));
          beams.push(inked(new VF.Beam(group)));
        });
      } catch(e){ tuplets = []; }
    }
    beams.forEach(inked);
    new VF.Formatter().joinVoices([voice]).format([voice], justifyWidth);
    voice.draw(ctx, stave);
    beams.forEach(function(b){ b.setContext(ctx).draw(); });
    tuplets.forEach(function(t){ t.setContext(ctx); t.draw(); });
    // Map each event index to its drawn SVG group, for playback highlighting.
    // VexFlow appends one .vf-stavenote group per tickable, in order.
    var tickEls = sysDiv.querySelectorAll('.vf-stavenote');
    if (tickEls.length === sysTickGi.length){
      sysTickGi.forEach(function(gi, idx){ container._noteEls[gi] = tickEls[idx]; });
    }
    // Chord labels and finger digits, drawn into the same SVG.
    var svg = sysDiv.querySelector('svg');
    if (svg){
      notes.forEach(function(sn, noteIdx){
        if (sn._gi === undefined) return;
        var ev = ex.events[sn._gi];
        var x = sn.getAbsoluteX() + 10;
        if (ev.label){
          var labelEl = svgText(svg, x, 16, ev.label, 13, 'bold', '#eb6f92', 'middle', systemLimit ? null : 'chord-label');
          if (labelEl && !systemLimit){
            labelEl.dataset.exId = ex.id;
            labelEl.dataset.chordEvent = String(sn._gi);
            labelEl.setAttribute('role', 'button');
            labelEl.setAttribute('tabindex', '0');
            labelEl.setAttribute('aria-label', 'Show chord diagram for ' + ev.label);
            var labelTitle = document.createElementNS('http://www.w3.org/2000/svg', 'title');
            labelTitle.textContent = 'Show ' + ev.label + ' chord diagram';
            labelEl.appendChild(labelTitle);
            labelEl.addEventListener('click', function(clickEv){
              clickEv.preventDefault();
              clickEv.stopPropagation();
              openChordDiagram(ex.id, sn._gi);
            });
            labelEl.addEventListener('keydown', function(keyEv){
              if (keyEv.key !== 'Enter' && keyEv.key !== ' ') return;
              keyEv.preventDefault();
              keyEv.stopPropagation();
              openChordDiagram(ex.id, sn._gi);
            });
          }
        }
        if (showFingering){
          var ys = sn.getYs ? sn.getYs() : [];
          var fgList = fins[sn._gi] || [];
          // Place digits clear of the stem as drawn (beam generation can flip
          // the direction set above, so read the final one off the note).
          // Stem-up stems sit at the notehead right edge, stem-down at the left.
          var stemDirFinal = sn.getStemDirection ? sn.getStemDirection() : 1;
          var noteX = sn.getAbsoluteX();
          if (sn._sorted.length === 1 && fgList.length){
            var y0 = ys.length ? ys[0] : 60;
            var dx, dy;
            if (stemDirFinal > 0){ dx = noteX + 6; dy = y0 + 22; }
            else { dx = noteX + 10; dy = Math.max(16, y0 - 12); }
            svgText(svg, dx, dy, String(fgList[0].finger), 12, 'bold', '#eb6f92', 'middle', 'fingering-digit');
          } else if (sn._sorted.length > 1){
            var nextX = notes[noteIdx + 1] ? notes[noteIdx + 1].getAbsoluteX() : Infinity;
            sn._sorted.forEach(function(td, i){
              var fg = fgList[i];
              if (!fg || !ys[i]) return;
              var cdx = Math.min(noteX + 26, nextX - 4);
              svgText(svg, cdx, ys[i] + 4, String(fg.finger), 11, 'bold', '#eb6f92', 'middle', 'fingering-digit');
            });
          }
        }
      });
    }
  });
}

// --- State and persistence ---
var STORAGE_KEY = 'virtuoso-progress-v1';
var PREFS_KEY = 'virtuoso-prefs-v1';
var QUALITY_WEIGHT = {clean: 1, almost: 0.7, messy: 0.4};
var state = {
  sessions: [],
  showFingering: false,
  metronomeVolume: 0.7,
  options: {spaced:false, recall:false, interleave:false, fade:false, calibration:false, goals:false, loop:false, cueText:''},
  view: 'home', cat: 'all', key: 'all', q: '', sort: 'curriculum', page: 1, perPage: 9,
  listKind: 'category', listLessonId: null,
  modalExerciseId: null, modalNavIds: [], modalNavPos: -1,
  lessonId: null, lessonPos: 0,
  mixedQueue: [], mixedPos: 0,
  fingeringReveal: {}, recallRevealed: {}, loopIndex: 0
};
function loadState(){
  try {
    var raw = localStorage.getItem(STORAGE_KEY);
    if (raw) state.sessions = JSON.parse(raw) || [];
  } catch(e){ state.sessions = []; }
  try {
    var prefs = JSON.parse(localStorage.getItem(PREFS_KEY) || '{}');
    if (typeof prefs.metronomeVolume === 'number' && isFinite(prefs.metronomeVolume)) state.metronomeVolume = Math.max(0, Math.min(1, prefs.metronomeVolume));
    if (prefs.options && typeof prefs.options === 'object'){
      Object.keys(state.options).forEach(function(k){
        if (typeof prefs.options[k] !== typeof state.options[k]) return;
        if (k === 'cueText' || typeof prefs.options[k] === 'boolean') state.options[k] = prefs.options[k];
      });
    }
  } catch(e){}
}
function saveState(){
  try { localStorage.setItem(STORAGE_KEY, JSON.stringify(state.sessions)); } catch(e){}
  try { localStorage.setItem(PREFS_KEY, JSON.stringify({metronomeVolume: state.metronomeVolume, options: state.options})); } catch(e){}
}
function exById(id){
  for (var i = 0; i < EXERCISES.length; i++) if (EXERCISES[i].id === id) return EXERCISES[i];
  return null;
}
function sessionsFor(exId){
  return state.sessions.filter(function(s){ return s.exId === exId; });
}
function metrics(ex){
  var list = sessionsFor(ex.id);
  var weightedReps = 0, bestBpm = 0, minutes = 0, prevTs = null;
  list.forEach(function(s){
    var credit = (s.minutes / 5) * (QUALITY_WEIGHT[s.quality] || 1);
    // Spaced review: a repeat within a day of the previous session for this
    // exercise counts half, so mastery tracks retention over time.
    if (state.options.spaced && prevTs !== null && s.ts - prevTs < 86400000) credit *= 0.5;
    prevTs = s.ts;
    weightedReps += credit;
    if (s.bpm > bestBpm) bestBpm = s.bpm;
    minutes += s.minutes;
  });
  var repScore = Math.min(weightedReps / 8, 1);
  var tempoScore = ex.targetBpm ? Math.min(bestBpm / ex.targetBpm, 1) : 0;
  var score = list.length ? Math.round(100 * (0.55 * repScore + 0.45 * tempoScore)) : 0;
  if (list.length && repScore >= 1 && tempoScore >= 1) score = 100;
  var level;
  if (!list.length) level = 'Not started';
  else if (score >= 100) level = 'Mastered';
  else if (score >= 85) level = 'Almost there';
  else if (score >= 65) level = 'Solid';
  else if (score >= 35) level = 'Building';
  else level = 'Starting';
  return {count: list.length, weightedReps: weightedReps, bestBpm: bestBpm, minutes: minutes, score: score, level: level, mastered: score >= 100};
}
function overallStats(){
  var totalScore = 0, mastered = 0, minutes = 0;
  EXERCISES.forEach(function(ex){
    var m = metrics(ex);
    totalScore += m.score;
    if (m.mastered) mastered++;
    minutes += m.minutes;
  });
  var days = {};
  state.sessions.forEach(function(s){
    var d = new Date(s.ts);
    var key = d.getFullYear() + '-' + (d.getMonth()+1) + '-' + d.getDate();
    days[key] = true;
  });
  var streak = 0;
  var cursor = new Date();
  function dayKey(dt){ return dt.getFullYear() + '-' + (dt.getMonth()+1) + '-' + dt.getDate(); }
  if (!days[dayKey(cursor)]) cursor.setDate(cursor.getDate() - 1);
  while (days[dayKey(cursor)]){ streak++; cursor.setDate(cursor.getDate() - 1); }
  var pct = EXERCISES.length ? Math.round(100 * totalScore / (100 * EXERCISES.length)) : 0;
  var rank;
  if (pct >= 100) rank = 'Myelinated guitarist';
  else if (pct >= 85) rank = 'Performance ready';
  else if (pct >= 60) rank = 'Advanced';
  else if (pct >= 35) rank = 'Solid player';
  else if (pct >= 10) rank = 'Practising';
  else rank = 'Beginner';
  return {pct: pct, rank: rank, minutes: minutes, sessions: state.sessions.length, streak: streak, mastered: mastered, total: EXERCISES.length};
}
function logSession(exId, bpm, quality, extra, minutes){
  bpm = Math.round(Math.max(30, Math.min(300, bpm || 60)));
  minutes = (typeof minutes === 'number' && minutes > 0) ? Math.round(minutes * 600) / 600 : 5;
  var session = {id: 's' + Date.now() + '-' + Math.floor(Math.random()*1e6), exId: exId, ts: Date.now(), minutes: minutes, bpm: bpm, quality: quality || 'clean'};
  if (extra){
    if (extra.prediction) session.prediction = extra.prediction;
    if (extra.note) session.note = extra.note;
  }
  state.sessions.push(session);
  saveState();
}
// --- Audio: global metronome and sheet-music playback ---
// One shared AudioContext. The metronome schedules clicks ahead through a
// per-run gain node, so stopping disconnects future clicks at once.
var audioCtx = null;
var metronomeMaster = null;
var metronomeRunGain = null;
var metronomeTimerId = null;
var metronomeRunId = 0;
var metronomeVisualTimers = [];
var metronomeBeatIndex = 0;
var metronomeNextTime = 0;
var metronomeBpm = 60;
var metronomeExId = null;
var currentPlayback = null;
var playbackRequestId = 0;
var DEFAULT_BPM = 80;
function clampBpm(value){
  var bpm = Math.round(value);
  if (!isFinite(bpm)) return DEFAULT_BPM;
  return Math.max(30, Math.min(300, bpm));
}
var audioUnlockPlayed = false;
function unlockAudioPlayback(){
  // iOS Safari mutes Web Audio while the ring or silent switch is on, but
  // not media elements. Playing one silent sample inside the tap puts the
  // page in the playback audio category, and the AudioSession API asks for
  // the same category directly where Safari supports it.
  try {
    if (navigator.audioSession) navigator.audioSession.type = 'playback';
  } catch(e){}
  if (audioUnlockPlayed) return;
  audioUnlockPlayed = true;
  try {
    var silent = new Audio('data:audio/wav;base64,UklGRiQAAABXQVZFZm10IBAAAAABAAEARKwAAIhAAQACABAAZGF0mQAAAAAA');
    var played = silent.play();
    if (played && played.catch) played.catch(function(){});
  } catch(e){}
}
function discardAudioContext(){
  if (!audioCtx) return;
  try { audioCtx.close(); } catch(e){}
  audioCtx = null;
  metronomeMaster = null;
  metronomeRunGain = null;
  pluckBufferCache = {};
  pickNoiseBuffer = null;
}
function ensureAudioContext(){
  try {
    // iOS Safari puts a context into the non-standard interrupted state
    // after the page is backgrounded, and resume() does not reliably revive
    // a context in that state. Replace it instead of scheduling tones on a
    // clock that never advances, which left Start and Play silent.
    if (audioCtx && audioCtx.state === 'interrupted') discardAudioContext();
    if (!audioCtx){
      var AudioContextCtor = window.AudioContext || window.webkitAudioContext;
      if (!AudioContextCtor) return null;
      audioCtx = new AudioContextCtor();
      metronomeMaster = audioCtx.createGain();
      metronomeMaster.connect(audioCtx.destination);
      applyMetronomeVolume();
      unlockAudioPlayback();
    }
    if (audioCtx.state !== 'running') audioCtx.resume();
    return audioCtx;
  } catch(e){ return null; }
}
function ensureAudioContextReady(){
  // Callers schedule tones against the audio clock, so wait until resume()
  // has actually run the context instead of scheduling on a frozen clock.
  var ctx = ensureAudioContext();
  if (!ctx) return Promise.resolve(null);
  if (ctx.state === 'running') return Promise.resolve(ctx);
  var resumePromise = null;
  try { resumePromise = ctx.resume(); } catch(e){ return Promise.resolve(null); }
  if (!resumePromise || !resumePromise.then) return Promise.resolve(ctx);
  return resumePromise.then(function(){
    return ctx.state === 'running' ? ctx : null;
  }, function(){ return null; });
}
function applyMetronomeVolume(){
  if (metronomeMaster && audioCtx) metronomeMaster.gain.setTargetAtTime(Math.pow(state.metronomeVolume, 1.5), audioCtx.currentTime, 0.02);
}
function syncMetronomeVolumeUI(){
  var slider = document.getElementById('metronome-volume');
  var value = document.getElementById('metronome-volume-value');
  if (slider) slider.value = Math.round(state.metronomeVolume * 100);
  if (value) value.textContent = Math.round(state.metronomeVolume * 100) + '%';
}
function updateMetronomeBar(){
  var bar = document.getElementById('metronome-bar');
  if (!bar) return;
  var status = document.getElementById('metronome-status');
  var running = !!metronomeTimerId;
  bar.classList.toggle('running', running);
  if (running){
    var ex = exById(metronomeExId);
    if (status) status.textContent = (ex ? ex.title + ' - ' : '') + metronomeBpm + ' bpm';
  } else {
    if (status) status.textContent = 'Not running - press Start on an exercise';
    var pulse = document.getElementById('metronome-pulse');
    if (pulse) pulse.className = '';
  }
}
function pulseMetronomeBeat(accent){
  var pulse = document.getElementById('metronome-pulse');
  if (!pulse) return;
  pulse.className = accent ? 'accent on' : 'on';
  var runId = metronomeRunId;
  metronomeVisualTimers.push(setTimeout(function(){
    if (runId === metronomeRunId && metronomeTimerId) pulse.className = '';
  }, 110));
}
function scheduleClick(when, accent){
  var osc = audioCtx.createOscillator();
  var gain = audioCtx.createGain();
  osc.type = 'sine';
  osc.frequency.value = accent ? 1568 : 1046;
  var peak = accent ? 0.9 : 0.5;
  gain.gain.setValueAtTime(0, when);
  gain.gain.linearRampToValueAtTime(peak, when + 0.002);
  gain.gain.exponentialRampToValueAtTime(0.0001, when + 0.055);
  osc.connect(gain);
  gain.connect(metronomeRunGain);
  osc.start(when);
  osc.stop(when + 0.08);
  var runId = metronomeRunId;
  metronomeVisualTimers.push(setTimeout(function(){
    if (runId === metronomeRunId && metronomeTimerId) pulseMetronomeBeat(accent);
  }, Math.max(0, (when - audioCtx.currentTime) * 1000)));
}
function metronomeScheduler(){
  if (!audioCtx || !metronomeRunGain) return;
  while (metronomeNextTime < audioCtx.currentTime + 0.35){
    scheduleClick(metronomeNextTime, metronomeBeatIndex % 4 === 0);
    metronomeBeatIndex++;
    metronomeNextTime += 60 / metronomeBpm;
  }
}
function startMetronome(exId, bpm){
  stopMetronome();
  var runId = metronomeRunId;
  metronomeExId = exId;
  metronomeBpm = clampBpm(bpm);
  metronomeBeatIndex = 0;
  ensureAudioContextReady().then(function(ctx){
    if (!ctx || runId !== metronomeRunId) return;
    metronomeRunGain = ctx.createGain();
    metronomeRunGain.connect(metronomeMaster);
    metronomeNextTime = ctx.currentTime + 0.08;
    metronomeTimerId = setInterval(metronomeScheduler, 40);
    metronomeScheduler();
    updateMetronomeBar();
  });
}
function stopMetronome(){
  metronomeRunId++;
  if (metronomeTimerId){ clearInterval(metronomeTimerId); metronomeTimerId = null; }
  metronomeVisualTimers.forEach(function(id){ clearTimeout(id); });
  metronomeVisualTimers = [];
  if (metronomeRunGain && audioCtx){
    var runGain = metronomeRunGain;
    try {
      runGain.gain.setTargetAtTime(0, audioCtx.currentTime, 0.015);
      setTimeout(function(){ try { runGain.disconnect(); } catch(e){} }, 120);
    } catch(e){}
  }
  metronomeRunGain = null;
  metronomeExId = null;
  updateMetronomeBar();
}
// --- Plucked-string tone ---
// Karplus-Strong: seed one period of the string with a harmonic-rich burst
// (a decaying harmonic series plus smoothed noise, so the fundamental is
// present at every pitch), then recirculate it through a fractional delay
// with an averaging lowpass. Higher harmonics die faster than the
// fundamental, which is what makes the decay brighten-down like a plucked
// string instead of holding a constant synth timbre. One buffer is cached
// per pitch. A short filtered noise burst adds the pick attack on top.
var pluckBufferCache = {};
var pickNoiseBuffer = null;
function pluckBufferFor(midi){
  var cached = pluckBufferCache[midi];
  if (cached) return cached;
  var freq = 440 * Math.pow(2, (midi - 69) / 12);
  var sampleRate = audioCtx.sampleRate;
  var numSamples = Math.floor(2.5 * sampleRate);
  var buffer = audioCtx.createBuffer(1, numSamples, sampleRate);
  var data = buffer.getChannelData(0);
  var periodSamples = sampleRate / freq;
  var numExcitationSamples = Math.max(2, Math.ceil(periodSamples));
  var harmonicPhases = [];
  for (var h = 1; h <= 10; h++) harmonicPhases.push(2 * Math.PI * Math.random());
  var smoothedNoise = 0;
  var peak = 0;
  for (var i = 0; i < numExcitationSamples; i++){
    var harmonicSum = 0;
    for (var h2 = 1; h2 <= 10; h2++){
      harmonicSum += Math.sin(2 * Math.PI * h2 * i / periodSamples + harmonicPhases[h2 - 1]) / Math.pow(h2, 1.15);
    }
    var noise = 2 * Math.random() - 1;
    smoothedNoise = 0.5 * smoothedNoise + 0.5 * noise;
    var excitationSample = 0.55 * harmonicSum + 0.35 * smoothedNoise;
    data[i] = excitationSample;
    if (Math.abs(excitationSample) > peak) peak = Math.abs(excitationSample);
  }
  // Per-period gain for a 3 second decay to -60 dB, before the averaging
  // lowpass removes the higher harmonics faster than the fundamental.
  var gainPerPeriod = Math.pow(0.001, 1 / (3 * freq));
  // Less averaging on high strings: full averaging would kill their
  // fundamental within a few hundred milliseconds.
  var averageWeight = Math.min(1, 250 / freq);
  for (var n = numExcitationSamples; n < numSamples; n++){
    var readPosition = n - periodSamples;
    var readIndex = Math.floor(readPosition);
    var readFraction = readPosition - readIndex;
    var first = data[readIndex] * (1 - readFraction) + data[readIndex + 1] * readFraction;
    var secondIndex = Math.min(readIndex + 2, numSamples - 1);
    var second = data[readIndex + 1] * (1 - readFraction) + data[secondIndex] * readFraction;
    var sample = gainPerPeriod * ((1 - averageWeight) * first + averageWeight * 0.5 * (first + second));
    data[n] = sample;
    if (Math.abs(sample) > peak) peak = Math.abs(sample);
  }
  if (peak > 0){
    var normalizeScale = 0.9 / peak;
    for (var j = 0; j < numSamples; j++) data[j] *= normalizeScale;
  }
  pluckBufferCache[midi] = buffer;
  return buffer;
}
function getPickNoiseBuffer(){
  if (pickNoiseBuffer) return pickNoiseBuffer;
  var numSamples = Math.floor(0.05 * audioCtx.sampleRate);
  pickNoiseBuffer = audioCtx.createBuffer(1, numSamples, audioCtx.sampleRate);
  var data = pickNoiseBuffer.getChannelData(0);
  for (var i = 0; i < numSamples; i++) data[i] = 2 * Math.random() - 1;
  return pickNoiseBuffer;
}
function scheduleTone(dest, midi, when, durSeconds, velocity){
  var source = audioCtx.createBufferSource();
  source.buffer = pluckBufferFor(midi);
  var filter = audioCtx.createBiquadFilter();
  filter.type = 'lowpass';
  filter.frequency.value = 8500;
  filter.Q.value = 0.5;
  var gain = audioCtx.createGain();
  var decaySeconds = Math.max(0.3, Math.min(2.4, 1.35 * durSeconds + 0.08));
  var releaseSeconds = Math.min(0.35, 0.4 * decaySeconds);
  var fadeStart = when + decaySeconds - releaseSeconds;
  gain.gain.setValueAtTime(0, when);
  gain.gain.linearRampToValueAtTime(velocity, when + 0.003);
  gain.gain.setValueAtTime(velocity, fadeStart);
  gain.gain.exponentialRampToValueAtTime(0.0001, when + decaySeconds);
  source.connect(filter);
  filter.connect(gain);
  gain.connect(dest);
  source.start(when);
  source.stop(when + decaySeconds + 0.05);
  var pick = audioCtx.createBufferSource();
  pick.buffer = getPickNoiseBuffer();
  var pickFilter = audioCtx.createBiquadFilter();
  pickFilter.type = 'highpass';
  pickFilter.frequency.value = 1800;
  var pickGain = audioCtx.createGain();
  pickGain.gain.setValueAtTime(0, when);
  pickGain.gain.linearRampToValueAtTime(0.35 * velocity, when + 0.002);
  pickGain.gain.exponentialRampToValueAtTime(0.0001, when + 0.03);
  pick.connect(pickFilter);
  pickFilter.connect(pickGain);
  pickGain.connect(dest);
  pick.start(when);
  pick.stop(when + 0.05);
}
function iconText(icon, text){
  return '<span aria-hidden="true">' + icon + '</span> ' + esc(text);
}
function syncListenButtons(){
  document.querySelectorAll('[data-listen-ex-id]').forEach(function(btn){
    var playing = !!currentPlayback && currentPlayback.exId === btn.getAttribute('data-listen-ex-id');
    btn.innerHTML = playing ? iconText('■', 'Stop') : iconText('▶', 'Play');
    btn.classList.toggle('listening', playing);
  });
}
function clearPlaybackHighlight(){
  document.querySelectorAll('.note-playing').forEach(function(el){ el.classList.remove('note-playing'); });
  document.querySelectorAll('.playback-active').forEach(function(el){ el.classList.remove('playback-active'); });
}
function stopPlayback(){
  playbackRequestId++;
  clearPlaybackHighlight();
  if (!currentPlayback){ syncListenButtons(); return; }
  var playback = currentPlayback;
  currentPlayback = null;
  if (playback.endTimer) clearTimeout(playback.endTimer);
  playback.highlightTimers.forEach(function(id){ clearTimeout(id); });
  if (audioCtx && playback.gainNode){
    try {
      playback.gainNode.gain.setTargetAtTime(0, audioCtx.currentTime, 0.02);
      setTimeout(function(){ try { playback.gainNode.disconnect(); } catch(e){} }, 150);
    } catch(e){}
  }
  syncListenButtons();
}
function toggleListen(ex, bpm, events, holder){
  if (currentPlayback && currentPlayback.exId === ex.id){ stopPlayback(); return; }
  stopPlayback();
  if (practiceTimer) cancelPracticeTimer(practiceTimer.exId);
  var requestId = ++playbackRequestId;
  ensureAudioContextReady().then(function(ctx){
    if (requestId !== playbackRequestId) return;
    if (!ctx || !events || !events.length) return;
    var gainNode = ctx.createGain();
    gainNode.gain.value = 0.9;
    var compressor = ctx.createDynamicsCompressor();
    compressor.threshold.value = -20;
    compressor.knee.value = 18;
    compressor.ratio.value = 3;
    compressor.attack.value = 0.003;
    compressor.release.value = 0.24;
    gainNode.connect(compressor);
    compressor.connect(ctx.destination);
    var playback = {exId: ex.id, gainNode: gainNode, endTimer: null, holder: holder || null, highlightTimers: []};
    currentPlayback = playback;
    if (playback.holder) playback.holder.classList.add('playback-active');
    var beatSeconds = 60 / clampBpm(bpm);
    var when = ctx.currentTime + 0.09;
    var startWhen = when;
    events.forEach(function(ev){
      var durSeconds = eventBeats(ev) * beatSeconds;
      if (ev.notes.length){
        var velocity = ev.notes.length > 1 ? 0.13 : 0.2;
        ev.notes.forEach(function(n){ scheduleTone(gainNode, n.m, when, durSeconds, velocity); });
      }
      var gi = ex.events.indexOf(ev);
      if (playback.holder && gi >= 0){
        playback.highlightTimers.push(setTimeout(function(){
          if (currentPlayback !== playback || !playback.holder._noteEls) return;
          playback.holder.querySelectorAll('.note-playing').forEach(function(el){ el.classList.remove('note-playing'); });
          var el = playback.holder._noteEls[gi];
          if (el) el.classList.add('note-playing');
        }, Math.max(0, (when - ctx.currentTime) * 1000)));
      }
      when += durSeconds;
    });
    currentPlayback.endTimer = setTimeout(stopPlayback, Math.max(300, (when - startWhen) * 1000 + 250));
    syncListenButtons();
  });
}
function modalListenEvents(ex){
  if (state.options.loop){
    var systems = chunkSystems(ex.events);
    var sys = systems[Math.max(0, Math.min(state.loopIndex, systems.length - 1))];
    if (sys && sys.length) return sys;
  }
  return ex.events;
}
var sessionToastTimer = null;
var sessionToastHideTimer = null;
function hideSessionToast(){
  var el = document.getElementById('session-toast');
  if (!el || el.hidden) return;
  el.classList.remove('show');
  if (sessionToastTimer){ clearTimeout(sessionToastTimer); sessionToastTimer = null; }
  sessionToastHideTimer = setTimeout(function(){ el.hidden = true; }, 320);
}
function showSessionComplete(exId, minutes, bpm, quality, before, after){
  var ex = exById(exId);
  var el = document.getElementById('session-toast');
  if (!ex || !el) return;
  document.getElementById('session-toast-title').textContent = ex.title;
  document.getElementById('session-toast-detail').textContent = formatMinutes(minutes) + ' at ' + clampBpm(bpm) + ' bpm' + (quality ? ' - ' + quality : '');
  var delta = before ? after.score - before.score : 0;
  var html = (after.mastered && !(before && before.mastered)) ? '<span class="gain">Mastered</span> - ' + after.score + '%' : after.level + ' - ' + after.score + '%';
  if (delta > 0) html += ' <span class="gain">(+' + delta + '%)</span>';
  document.getElementById('session-toast-progress').innerHTML = html;
  if (sessionToastTimer) clearTimeout(sessionToastTimer);
  if (sessionToastHideTimer) clearTimeout(sessionToastHideTimer);
  el.hidden = false;
  el.classList.remove('show');
  requestAnimationFrame(function(){ requestAnimationFrame(function(){ el.classList.add('show'); }); });
  sessionToastTimer = setTimeout(hideSessionToast, 3800);
  var card = document.querySelector('.card[data-ex-id="' + exId + '"]');
  var flashed = [];
  if (card) flashed.push(card);
  if (state.modalExerciseId === exId){
    var modal = document.querySelector('.modal');
    if (modal) flashed.push(modal);
  }
  flashed.forEach(function(node){ node.classList.add('session-flash'); });
  setTimeout(function(){ flashed.forEach(function(node){ node.classList.remove('session-flash'); }); }, 1300);
}
var practiceTimer = null;
var practiceTimerTick = null;
function formatMinutes(minutes){
  if (minutes > 0 && minutes < 1) return Math.round(60 * minutes) + ' sec';
  var rounded = Math.round((minutes || 0) * 10) / 10;
  return (rounded % 1 === 0 ? String(rounded) : rounded.toFixed(1)) + ' min';
}
function formatElapsed(ms){
  var totalSeconds = Math.floor(ms / 1000);
  var hours = Math.floor(totalSeconds / 3600);
  var minutes = Math.floor((totalSeconds % 3600) / 60);
  var seconds = totalSeconds % 60;
  function pad(n){ return ('0' + n).slice(-2); }
  return (hours ? hours + ':' + pad(minutes) : pad(minutes)) + ':' + pad(seconds);
}
function refreshPracticeTimerButtons(){
  document.querySelectorAll('[data-practice-timer]').forEach(function(btn){
    var exId = btn.getAttribute('data-practice-ex-id');
    var runningForThis = !!practiceTimer && exId === practiceTimer.exId;
    btn.disabled = !!practiceTimer && !runningForThis;
    btn.hidden = runningForThis;
    btn.textContent = 'Start';
    btn.classList.toggle('running', runningForThis);
    if (!runningForThis) btn.classList.remove('done');
  });
  document.querySelectorAll('[data-practice-stop]').forEach(function(wrap){
    var exId = wrap.getAttribute('data-practice-ex-id');
    var runningForThis = !!practiceTimer && exId === practiceTimer.exId;
    wrap.hidden = !runningForThis;
    wrap.querySelectorAll('[data-stop-quality]').forEach(function(btn){ btn.disabled = !runningForThis; });
  });
  document.querySelectorAll('[data-listen-ex-id]').forEach(function(btn){
    var exId = btn.getAttribute('data-listen-ex-id');
    btn.hidden = !!practiceTimer && exId === practiceTimer.exId;
  });
  document.querySelectorAll('[data-practice-cancel]').forEach(function(btn){
    var exId = btn.getAttribute('data-practice-ex-id');
    var runningForThis = !!practiceTimer && exId === practiceTimer.exId;
    btn.hidden = !runningForThis;
    btn.disabled = !runningForThis;
  });
}
function togglePracticeTimer(exId, readSession){
  if (!practiceTimer){
    var startDetails = readSession ? readSession() : {};
    stopPlayback();
    practiceTimer = {exId: exId, startedAt: Date.now(), bpm: clampBpm(startDetails.bpm)};
    startMetronome(exId, practiceTimer.bpm);
    practiceTimerTick = setInterval(refreshPracticeTimerButtons, 1000);
    refreshPracticeTimerButtons();
    return {started: true};
  }
  if (practiceTimer.exId !== exId) return null;
  var minutes = (Date.now() - practiceTimer.startedAt) / 60000;
  var ex = exById(exId);
  var before = ex ? metrics(ex) : null;
  practiceTimer = null;
  clearInterval(practiceTimerTick);
  practiceTimerTick = null;
  stopMetronome();
  var details = readSession ? readSession() : {};
  logSession(exId, details.bpm, details.quality, details.extra, minutes);
  refreshPracticeTimerButtons();
  refreshAfterLog(exId);
  if (ex) showSessionComplete(exId, minutes, details.bpm, details.quality, before, metrics(ex));
  return {started: false, minutes: minutes};
}
function cancelPracticeTimer(exId){
  if (!practiceTimer || practiceTimer.exId !== exId) return null;
  var minutes = (Date.now() - practiceTimer.startedAt) / 60000;
  practiceTimer = null;
  clearInterval(practiceTimerTick);
  practiceTimerTick = null;
  stopMetronome();
  refreshPracticeTimerButtons();
  return {cancelled: true, minutes: minutes};
}
function showPracticeLogged(btn, minutes){
  btn.innerHTML = iconText('✓', 'Logged ' + formatMinutes(minutes));
  btn.classList.add('done');
  btn.classList.remove('running');
  setTimeout(refreshPracticeTimerButtons, 1800);
}
function showPracticeCancelled(btn){
  btn.innerHTML = iconText('✕', 'Cancelled');
  btn.classList.remove('running');
  setTimeout(refreshPracticeTimerButtons, 1800);
}
function undoLastFor(exId){
  for (var i = state.sessions.length - 1; i >= 0; i--){
    if (!exId || state.sessions[i].exId === exId){ state.sessions.splice(i, 1); break; }
  }
  saveState();
}
function suggestedBpm(ex){
  var lastSession = null;
  sessionsFor(ex.id).forEach(function(session){ if (!lastSession || session.ts >= lastSession.ts) lastSession = session; });
  if (lastSession) return clampBpm(lastSession.bpm);
  return DEFAULT_BPM;
}

// --- Practice options ---
function fingeringVisible(ex){
  if (!state.showFingering) return false;
  if (state.fingeringReveal[ex.id]) return true;
  if (state.options.fade && sessionsFor(ex.id).length >= 2) return false;
  return true;
}
function fingeringFaded(ex){
  return state.showFingering && state.options.fade && !state.fingeringReveal[ex.id] && sessionsFor(ex.id).length >= 2;
}
function recallActive(ex){
  return state.options.recall && !state.recallRevealed[ex.id] && sessionsFor(ex.id).length > 0;
}
function recallPlaceholder(ex, onReveal, showButton){
  var wrap = document.createElement('div');
  wrap.className = 'recall-box';
  var p = document.createElement('p');
  p.textContent = 'Recall mode: play this from memory first, then check it against the staff.';
  var b = document.createElement('button');
  b.type = 'button';
  b.className = 'btn primary small';
  b.textContent = 'Reveal sheet music';
  b.addEventListener('click', function(ev){
    ev.stopPropagation();
    state.recallRevealed[ex.id] = true;
    onReveal();
  });
  wrap.appendChild(p);
  if (showButton !== false) wrap.appendChild(b);
  return wrap;
}
var DUE_GAP_DAYS = [1, 2, 4, 7, 14];
function dueTs(ex){
  var list = sessionsFor(ex.id);
  if (!list.length) return null;
  var gapDays = DUE_GAP_DAYS[Math.min(list.length - 1, DUE_GAP_DAYS.length - 1)];
  return list[list.length - 1].ts + gapDays * 86400000;
}
function dueLabel(ex){
  var ts = dueTs(ex);
  if (ts === null) return '';
  var now = new Date(), due = new Date(ts);
  var sameDay = now.getFullYear() === due.getFullYear() && now.getMonth() === due.getMonth() && now.getDate() === due.getDate();
  if (ts <= Date.now()) return sameDay ? 'Due today' : 'Due now';
  return 'Review ' + due.toLocaleDateString(undefined, {month: 'short', day: 'numeric'});
}
function nextMilestone(ex, m){
  if (m.mastered) return 'Mastered';
  var parts = [];
  var repsNeeded = 8 - m.weightedReps;
  if (repsNeeded > 0) parts.push(Math.ceil(repsNeeded) + (Math.ceil(repsNeeded) === 1 ? ' more clean session' : ' more clean sessions'));
  if (m.bestBpm < ex.targetBpm) parts.push('reach ' + ex.targetBpm + ' bpm (best ' + (m.bestBpm || 0) + ')');
  return parts.length ? 'Next: ' + parts.join(', ') : 'Mastered';
}
function esc(s){
  return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
}
function sessionExtrasHtml(s){
  var out = '';
  if (s.prediction) out += ' predicted ' + s.prediction + ' -';
  if (s.note) out += ' note: ' + s.note;
  return out;
}
function renderCueLine(){
  var el = document.getElementById('cue-line');
  if (!el) return;
  var cue = state.options.goals ? String(state.options.cueText || '').trim() : '';
  el.hidden = !cue;
  if (cue) el.textContent = 'Plan: five minutes ' + cue + ', then log it.';
}
// --- Filtering and rendering ---
function filteredExercises(){
  var list = EXERCISES.filter(function(ex){
    if (state.cat !== 'all' && !inCategory(ex, state.cat)) return false;
    if (state.key === 'technique'){ if (ex.keyRoot !== null) return false; }
    else if (state.key !== 'all'){ if (ex.keyRoot !== parseInt(state.key, 10)) return false; }
    if (state.q){
      var hay = (ex.title + ' ' + ex.subtitle + ' ' + ex.desc + ' ' + (ex.source ? ex.source.name : '') + ' ' + catNames(ex)).toLowerCase();
      if (hay.indexOf(state.q.toLowerCase()) < 0) return false;
    }
    return true;
  });
  if (state.sort === 'title') list.sort(function(a,b){ return a.title.localeCompare(b.title); });
  else if (state.sort === 'least') list.sort(function(a,b){ return metrics(a).count - metrics(b).count || a._idx - b._idx; });
  else if (state.sort === 'mastery') list.sort(function(a,b){ return metrics(b).score - metrics(a).score || a._idx - b._idx; });
  else if (state.sort === 'status') list.sort(function(a,b){
    var ma = metrics(a), mb = metrics(b);
    if ((ma.count === 0) !== (mb.count === 0)) return ma.count === 0 ? -1 : 1;
    return a._idx - b._idx;
  });
  else list.sort(function(a,b){ return a._idx - b._idx; });
  return list;
}
var notationObserver = null;
function observeNotation(el, ex){
  if (!notationObserver){
    notationObserver = new IntersectionObserver(function(entries){
      entries.forEach(function(entry){
        if (entry.isIntersecting){
          var holder = entry.target;
          renderCardNotation(holder);
          notationObserver.unobserve(holder);
        }
      });
    }, {rootMargin: '500px'});
  }
  el._exId = ex.id;
  notationObserver.observe(el);
}
function renderCardNotation(holder){
  var ex = exById(holder._exId);
  if (!ex) return;
  var key = String(fingeringVisible(ex)) + '|' + String(recallActive(ex));
  if (holder.dataset.rendered === key) return;
  holder.dataset.rendered = key;
  if (recallActive(ex)){
    holder.innerHTML = '';
    holder.appendChild(recallPlaceholder(ex, function(){
      holder.dataset.rendered = '';
      renderCardNotation(holder);
    }, false));
  } else {
    renderNotation(holder, ex, holder.clientWidth || 340, 1);
  }
}
// Cards carry only the first one or two sentences of the full description.
// The popover that a card opens holds the complete text.
function shortDesc(ex){
  var sentences = ex.desc.split('. ');
  var text = sentences.slice(0, 2).join('. ');
  if (sentences.length > 1 && text.charAt(text.length - 1) !== '.') text += '.';
  return text;
}
function openCardExercise(exId){
  if (isLessonList() && state.listLessonId){
    var items = lessonExercises(lessonById(state.listLessonId));
    for (var i = 0; i < items.length; i++){
      if (items[i].exercise.id === exId){ openLesson(state.listLessonId, i); return; }
    }
  }
  if (!isLessonList()){
    state.modalNavIds = filteredExercises().map(function(ex){ return ex.id; });
  }
  openModal(exId);
}
function buildCard(ex){
  var m = metrics(ex);
  var card = document.createElement('article');
  card.className = 'card';
  card.dataset.exId = ex.id;
  card.tabIndex = 0;
  card.setAttribute('role', 'button');
  card.setAttribute('aria-label', 'Open sheet music for ' + ex.title);
  var tags = tagsHtml(ex);
  card.innerHTML =
    '<div class="card-top"><span>' + tags + '</span>' +
    '<span class="pill' + (m.mastered ? ' mastered' : '') + '" data-field="pill">' + m.level + ' - ' + m.score + '%</span></div>' +
    '<h3>' + ex.title + '</h3>' +
    '<p class="subtitle">' + ex.subtitle + '</p>' +
    '<p class="desc">' + shortDesc(ex) + '</p>' +
    '<div class="staff" data-field="staff"></div>';
  linkifyChordNames(card.querySelector('h3'), ex);
  linkifyChordNames(card.querySelector('.subtitle'), ex);
  linkifyChordNames(card.querySelector('.desc'), ex);
  updateCardDynamic(card, ex);
  var staff = card.querySelector('[data-field="staff"]');
  observeNotation(staff, ex);
  card.addEventListener('click', function(){ openCardExercise(ex.id); });
  card.addEventListener('keydown', function(ev){
    if (ev.key === 'Enter' || ev.key === ' '){ ev.preventDefault(); openCardExercise(ex.id); }
  });
  return card;
}
function updateCardDynamic(card, ex){
  var m = metrics(ex);
  var pill = card.querySelector('[data-field="pill"]');
  if (pill){ pill.textContent = m.level + ' - ' + m.score + '%'; pill.classList.toggle('mastered', m.mastered); }
}
function refreshAfterLog(exId){
  renderStats();
  renderCategoryDescriptions();
  renderCategoryHeader();
  renderHistory();
  renderSuggestions();
  renderReviewStrip();
  var ex = exById(exId);
  if (ex){
    var card = document.querySelector('.card[data-ex-id="' + exId + '"]');
    if (card){
      updateCardDynamic(card, ex);
      var staff = card.querySelector('[data-field="staff"]');
      if (staff){ staff.dataset.rendered = ''; renderCardNotation(staff); }
    }
  }
  if (state.modalExerciseId === exId) fillModalMeta(ex);
}
function renderStats(){
  var s = overallStats();
  var circumference = 2 * Math.PI * 66;
  var ring = document.getElementById('ring-fg');
  ring.style.strokeDasharray = circumference.toFixed(1);
  ring.style.strokeDashoffset = (circumference * (1 - s.pct/100)).toFixed(1);
  document.getElementById('overall-pct').textContent = s.pct + '%';
  document.getElementById('rank-label').textContent = s.rank;
  document.getElementById('stat-minutes').textContent = Math.round(s.minutes * 10) / 10;
  document.getElementById('stat-sessions').textContent = s.sessions;
  document.getElementById('stat-streak').textContent = s.streak;
  document.getElementById('stat-mastered').textContent = s.mastered + ' / ' + s.total;
}
function progressForExercises(list){
  var avg = list.length ? Math.round(list.reduce(function(a,e){ return a + metrics(e).score; }, 0) / list.length) : 0;
  var done = list.filter(function(e){ return metrics(e).mastered; }).length;
  return {numExercises: list.length, averageScore: avg, numMastered: done};
}
function categoryProgress(cat){
  return progressForExercises(EXERCISES.filter(function(e){ return inCategory(e, cat.id); }));
}
function lessonListExercises(lessonIdParam){
  var lesson = lessonById(lessonIdParam);
  return lesson ? lessonExercises(lesson).map(function(item){ return item.exercise; }) : [];
}
function isLessonList(){
  return state.listKind === 'lesson';
}
function renderCategoryDescriptions(){
  var wrap = document.getElementById('category-descriptions');
  wrap.innerHTML = '';
  CATEGORIES.forEach(function(cat){
    var progress = categoryProgress(cat);
    var div = document.createElement('div');
    div.className = 'about-card';
    div.style.setProperty('--accent', cat.color);
    div.setAttribute('role', 'button');
    div.tabIndex = 0;
    div.innerHTML = '<h3>' + cat.name + '</h3><p>' + cat.blurb + '</p><p class="count">' + progress.averageScore + '% - ' + progress.numMastered + ' of ' + progress.numExercises + ' mastered</p>';
    div.addEventListener('click', function(){ enterCategory(cat.id); });
    div.addEventListener('keydown', function(ev){
      if (ev.key === 'Enter' || ev.key === ' '){ ev.preventDefault(); enterCategory(cat.id); }
    });
    wrap.appendChild(div);
  });
}
function syncSearchUI(value){
  var field = document.getElementById('search-field');
  var clear = document.getElementById('search-clear');
  if (!field || !clear) return;
  var q = typeof value === 'string' ? value.trim() : state.q;
  field.classList.toggle('has-query', !!q);
  clear.hidden = !q;
}
function renderCategoryHeader(){
  var viewEl = document.getElementById('view-category');
  var progressLine = document.getElementById('category-progress-line');
  var backBtn = document.getElementById('category-back');
  if (isLessonList()){
    var lesson = lessonById(state.listLessonId);
    if (!lesson) return;
    var lessonIndex = LESSONS.indexOf(lesson);
    var progress = progressForExercises(lessonListExercises(lesson.id));
    viewEl.style.setProperty('--accent', CATEGORIES[lessonIndex % CATEGORIES.length].color);
    document.getElementById('category-title').textContent = lesson.title;
    document.getElementById('category-blurb').textContent = lesson.focus;
    progressLine.textContent = progress.numMastered + ' of ' + progress.numExercises + ' exercises mastered';
    progressLine.classList.toggle('mastered', progress.numExercises > 0 && progress.numMastered === progress.numExercises);
    backBtn.textContent = 'Back to lessons';
    return;
  }
  if (state.cat === 'all'){
    var allProgress = progressForExercises(EXERCISES);
    viewEl.style.setProperty('--accent', '#908caa');
    document.getElementById('category-title').textContent = 'All Exercises';
    document.getElementById('category-blurb').textContent = 'Every exercise across all categories, with the same progress record.';
    progressLine.textContent = allProgress.numMastered + ' of ' + allProgress.numExercises + ' exercises mastered';
    progressLine.classList.toggle('mastered', allProgress.numExercises > 0 && allProgress.numMastered === allProgress.numExercises);
    var searchLabel = document.getElementById('search-label');
    if (searchLabel) searchLabel.textContent = 'Search all exercises';
    backBtn.textContent = 'Back to library';
    return;
  }
  var cat = catById(state.cat);
  if (!cat) return;
  var catProgress = categoryProgress(cat);
  viewEl.style.setProperty('--accent', cat.color);
  document.getElementById('category-title').textContent = cat.name;
  document.getElementById('category-blurb').textContent = cat.blurb;
  progressLine.textContent = catProgress.numMastered + ' of ' + catProgress.numExercises + ' exercises mastered';
  progressLine.classList.toggle('mastered', catProgress.numExercises > 0 && catProgress.numMastered === catProgress.numExercises);
  backBtn.textContent = 'Back to library';
}
function syncView(){
  var view = state.view;
  var isList = view === 'category';
  var isHome = view === 'home';
  document.getElementById('home-hero').hidden = !isHome;
  document.getElementById('view-home').hidden = !isHome;
  document.getElementById('view-category').hidden = !isList;
  document.getElementById('view-library').hidden = view !== 'library';
  document.getElementById('view-lessons').hidden = view !== 'lessons';
  document.getElementById('view-progress').hidden = view !== 'progress';
  document.getElementById('view-settings').hidden = view !== 'settings';
  document.getElementById('global-search-wrap').hidden = isList;
  document.getElementById('view-category').classList.toggle('lesson-list', isList && isLessonList());
  if (isList) renderCategoryHeader();
  var navView = view;
  if (isList) navView = isLessonList() ? 'lessons' : 'library';
  document.querySelectorAll('[data-nav]').forEach(function(link){
    var active = link.getAttribute('data-nav') === navView;
    link.classList.toggle('current', active);
    if (active) link.setAttribute('aria-current', 'page');
    else link.removeAttribute('aria-current');
  });
  var title = 'Myelinator - Jazz Guitar Exercises';
  if (view === 'library') title = 'Myelinator - Library';
  else if (view === 'lessons') title = 'Myelinator - Lessons';
  else if (view === 'progress') title = 'Myelinator - Progress';
  else if (view === 'settings') title = 'Myelinator - Settings';
  else if (isList && isLessonList()){
    var lesson = lessonById(state.listLessonId);
    if (lesson) title = 'Myelinator - ' + lesson.title;
  } else if (isList){
    title = state.cat === 'all' ? 'Myelinator - All Exercises' : 'Myelinator - ' + catById(state.cat).name;
  }
  document.title = title;
}
function enterCategory(catId){
  var cat = catById(catId);
  if (!cat) return;
  var isFresh = state.view !== 'category' || state.cat !== catId || isLessonList();
  state.view = 'category';
  state.listKind = 'category';
  state.listLessonId = null;
  state.cat = catId;
  state.page = 1;
  if (isFresh){
    state.q = '';
    var search = document.getElementById('search');
    if (search) search.value = '';
    var globalSearchEl = document.getElementById('global-search');
    if (globalSearchEl) globalSearchEl.value = '';
  }
  syncView();
  renderPage();
  window.scrollTo({top: 0});
  var hash = '#/category/' + catId;
  if (location.hash !== hash) location.hash = hash;
}
function enterLessonList(lessonIdParam){
  var lesson = lessonById(lessonIdParam);
  if (!lesson || !lessonExercises(lesson).length) return;
  state.view = 'category';
  state.listKind = 'lesson';
  state.listLessonId = lessonIdParam;
  state.page = 1;
  syncView();
  renderPage();
  window.scrollTo({top: 0});
  var hash = '#/lesson/' + lessonIdParam;
  if (location.hash !== hash) location.hash = hash;
}
function showPage(view, hash){
  state.view = view;
  state.listKind = 'category';
  state.listLessonId = null;
  state.modalNavIds = [];
  state.modalNavPos = -1;
  state.page = 1;
  if (view === 'home') state.cat = 'all';
  syncView();
  window.scrollTo({top: 0});
  if (location.hash !== hash) location.hash = hash;
}
function showHome(){ showPage('home', '#/'); }
function showLibrary(){ showPage('library', '#/library'); }
function showLessons(){ showPage('lessons', '#/lessons'); }
function showProgress(){ showPage('progress', '#/progress'); }
function showSettings(){ showPage('settings', '#/settings'); }
function backFromList(){
  if (isLessonList()) showLessons();
  else showLibrary();
}
function viewFromHash(){
  var hash = location.hash || '';
  var lessonMatch = /^#\/lesson\/(.+)$/.exec(hash);
  if (lessonMatch && lessonById(lessonMatch[1])){
    if (state.view !== 'category' || !isLessonList() || state.listLessonId !== lessonMatch[1]) enterLessonList(lessonMatch[1]);
    return;
  }
  var match = /^#\/category\/(.+)$/.exec(hash);
  if (match && catById(match[1])){
    if (state.view !== 'category' || state.cat !== match[1] || isLessonList()) enterCategory(match[1]);
    return;
  }
  if (hash === '#/library'){ if (state.view !== 'library') showLibrary(); return; }
  if (hash === '#/lessons'){ if (state.view !== 'lessons') showLessons(); return; }
  if (hash === '#/progress'){ if (state.view !== 'progress') showProgress(); return; }
  if (hash === '#/settings'){ if (state.view !== 'settings') showSettings(); return; }
  if (state.view !== 'home') showHome();
}
function renderPage(){
  var list, pageList, pages;
  if (isLessonList()){
    var lesson = lessonById(state.listLessonId);
    list = lessonListExercises(state.listLessonId);
    pageList = list;
    pages = 1;
  } else {
    list = filteredExercises();
    pages = Math.max(1, Math.ceil(list.length / state.perPage));
    if (state.page > pages) state.page = pages;
    var start = (state.page - 1) * state.perPage;
    pageList = list.slice(start, start + state.perPage);
  }
  var grid = document.getElementById('grid');
  grid.innerHTML = '';
  pageList.forEach(function(ex){ grid.appendChild(buildCard(ex)); });
  document.getElementById('result-line').textContent = isLessonList()
    ? list.length + ' exercises in ' + (lesson ? lesson.title : '')
    : list.length + ' exercises' + (state.cat !== 'all' ? ' in ' + catById(state.cat).name : '') +
    ' - page ' + state.page + ' of ' + pages;
  renderPager(pages);
  syncSearchUI();
  refreshPracticeTimerButtons();
  syncListenButtons();
  if (notationObserver){
    // Re-observe after a re-render so newly created cards get their notation.
    document.querySelectorAll('.staff').forEach(function(el){
      if (!el.dataset.rendered) notationObserver.observe(el);
    });
  }
}
function renderPager(pages){
  var wrap = document.getElementById('pager');
  wrap.innerHTML = '';
  function mkBtn(label, page, disabled, current){
    var b = document.createElement('button');
    b.type = 'button'; b.textContent = label; b.disabled = !!disabled;
    if (current) b.className = 'current';
    b.addEventListener('click', function(){ state.page = page; renderPage(); window.scrollTo({top: document.querySelector('.toolbar').offsetTop - 12, behavior:'smooth'}); });
    wrap.appendChild(b);
    return b;
  }
  mkBtn('Prev', state.page - 1, state.page <= 1, false);
  var lo = Math.max(1, state.page - 2), hi = Math.min(pages, state.page + 2);
  if (lo > 1){ mkBtn('1', 1, false, state.page === 1); if (lo > 2) { var s = document.createElement('span'); s.textContent = '...'; wrap.appendChild(s); } }
  for (var p = lo; p <= hi; p++) mkBtn(String(p), p, false, p === state.page);
  if (hi < pages){ if (hi < pages - 1){ var s2 = document.createElement('span'); s2.textContent = '...'; wrap.appendChild(s2); } mkBtn(String(pages), pages, false, state.page === pages); }
  mkBtn('Next', state.page + 1, state.page >= pages, false);
}
function renderHistory(){
  var wrap = document.getElementById('history-list');
  if (!state.sessions.length){
    wrap.innerHTML = '<p class="muted">No sessions yet. Press Start on any exercise when you begin practising.</p>';
    renderProgressGraphs();
    return;
  }
  wrap.innerHTML = '';
  state.sessions.slice(-12).reverse().forEach(function(s){
    var ex = exById(s.exId);
    var row = document.createElement('div');
    row.className = 'history-row';
    var when = new Date(s.ts).toLocaleString();
    row.innerHTML = '<span><strong>' + (ex ? ex.title : s.exId) + '</strong> - ' + formatMinutes(s.minutes) + ' at ' + s.bpm + ' bpm (' + s.quality + ')' + esc(sessionExtrasHtml(s)) + '</span><span class="when">' + when + '</span>';
    wrap.appendChild(row);
  });
  renderProgressGraphs();
}
// --- Progress page graphs ---
// Inline SVG charts over all stored sessions, following the modal chart
// pattern in tempoChartSvg and minutesChartSvg. renderHistory calls
// renderProgressGraphs, so the graphs refresh wherever Recent practice does:
// after logging from refreshAfterLog and after import or reset via renderAll.
function progressDayKey(day){
  return day.getFullYear() + '-' + (day.getMonth() + 1) + '-' + day.getDate();
}
function progressDayLabel(day){
  return day.toLocaleDateString(undefined, {month: 'short', day: 'numeric'});
}
function progressDayTitle(day){
  return day.toLocaleDateString(undefined, {weekday: 'short', month: 'short', day: 'numeric', year: 'numeric'});
}
function lastFourteenDayTotals(){
  var today = new Date();
  today.setHours(0, 0, 0, 0);
  var firstDay = new Date(today);
  firstDay.setDate(today.getDate() - 13);
  var minutesByDayKey = {};
  state.sessions.forEach(function(session){
    var dayKey = progressDayKey(new Date(session.ts));
    minutesByDayKey[dayKey] = (minutesByDayKey[dayKey] || 0) + (session.minutes || 0);
  });
  var dayTotals = [];
  for (var dayOffset = 0; dayOffset < 14; dayOffset++){
    var day = new Date(firstDay);
    day.setDate(firstDay.getDate() + dayOffset);
    dayTotals.push({date: day, minutes: minutesByDayKey[progressDayKey(day)] || 0});
  }
  return dayTotals;
}
function practiceMinutesByDayChartSvg(dayTotals){
  var width = 720, height = 220, left = 108, right = 12, top = 24, bottom = 28;
  var plotW = width - left - right, plotH = height - top - bottom;
  var topMinutes = 0;
  dayTotals.forEach(function(dayTotal){ if (dayTotal.minutes > topMinutes) topMinutes = dayTotal.minutes; });
  topMinutes = topMinutes * 1.15 || 5;
  var slot = plotW / dayTotals.length;
  var totalMinutes = dayTotals.reduce(function(sum, dayTotal){ return sum + dayTotal.minutes; }, 0);
  var bars = dayTotals.map(function(dayTotal, i){
    var h = plotH * Math.min(dayTotal.minutes, topMinutes) / topMinutes;
    var x = left + slot * i + Math.min(6, slot * 0.2), w = Math.max(2, slot - 2 * Math.min(6, slot * 0.2));
    var title = progressDayTitle(dayTotal.date) + ' - ' + formatMinutes(dayTotal.minutes);
    return '<rect x="' + x.toFixed(1) + '" y="' + (top + plotH - h).toFixed(1) + '" width="' + w.toFixed(1) + '" height="' + h.toFixed(1) + '" fill="#eee"><title>' + esc(title) + '</title></rect>';
  }).join('');
  var grid = [0, 0.5, 1].map(function(f){
    var y = (top + plotH - plotH * f).toFixed(1);
    return '<line x1="' + left + '" y1="' + y + '" x2="' + (width - right) + '" y2="' + y + '" stroke="#35314d" stroke-width="1"/><text x="' + (left - 6) + '" y="' + (Number(y) + 4) + '" text-anchor="end">' + formatMinutes(topMinutes * f) + '</text>';
  }).join('');
  var frame = '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + plotH + '" fill="none" stroke="#eee" stroke-width="1"/>';
  var summary = dayTotals.map(function(dayTotal){ return progressDayLabel(dayTotal.date) + ' ' + formatMinutes(dayTotal.minutes); }).join(', ');
  var ariaLabel = 'Practice minutes by day for the last 14 days from ' + progressDayLabel(dayTotals[0].date) + ' to ' + progressDayLabel(dayTotals[dayTotals.length - 1].date) + ', total ' + formatMinutes(totalMinutes) + ': ' + summary;
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="' + esc(ariaLabel) + '">' + grid + bars +
    '<text x="' + left + '" y="12">minutes</text>' +
    '<text x="' + left + '" y="' + (height - 8) + '">' + esc(progressDayLabel(dayTotals[0].date)) + '</text><text x="' + (width - right) + '" y="' + (height - 8) + '" text-anchor="end">' + esc(progressDayLabel(dayTotals[dayTotals.length - 1].date)) + '</text>' + frame + '</svg>';
}
function sessionsByQualityChartSvg(){
  var width = 720, rowH = 36, left = 108, right = 188, top = 16, bottom = 16;
  var height = top + bottom + 3 * rowH;
  var plotW = width - left - right;
  var qualityEntries = [
    {quality: 'clean', label: 'Clean', sessionCount: 0},
    {quality: 'almost', label: 'Almost', sessionCount: 0},
    {quality: 'messy', label: 'Messy', sessionCount: 0}
  ];
  state.sessions.forEach(function(session){
    var quality = ['clean', 'almost', 'messy'].indexOf(session.quality) >= 0 ? session.quality : 'almost';
    qualityEntries.forEach(function(entry){ if (entry.quality === quality) entry.sessionCount++; });
  });
  var totalSessions = qualityEntries.reduce(function(sum, entry){ return sum + entry.sessionCount; }, 0);
  var rows = qualityEntries.map(function(entry, i){
    var sharePct = totalSessions ? Math.round(100 * entry.sessionCount / totalSessions) : 0;
    var y = top + rowH * i + 6, barH = rowH - 12;
    var barW = totalSessions ? plotW * entry.sessionCount / totalSessions : 0;
    var detail = entry.sessionCount + (entry.sessionCount === 1 ? ' session' : ' sessions') + ' - ' + sharePct + '%';
    return '<text x="' + (left - 8) + '" y="' + (y + barH / 2 + 4) + '" text-anchor="end">' + entry.label + '</text>' +
      '<rect x="' + left + '" y="' + y + '" width="' + barW.toFixed(1) + '" height="' + barH + '" fill="' + sessionQualityColor(entry.quality) + '"><title>' + entry.label + ' - ' + detail + '</title></rect>' +
      '<text x="' + (left + barW + 8) + '" y="' + (y + barH / 2 + 4) + '">' + detail + '</text>';
  }).join('');
  var frame = '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + (height - top - bottom) + '" fill="none" stroke="#eee" stroke-width="1"/>';
  var summary = qualityEntries.map(function(entry){ return entry.label + ' ' + entry.sessionCount + (entry.sessionCount === 1 ? ' session ' : ' sessions ') + (totalSessions ? Math.round(100 * entry.sessionCount / totalSessions) : 0) + ' percent'; }).join(', ');
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="Sessions by quality: ' + esc(summary) + '">' + rows + frame + '</svg>';
}
function cumulativeMinutesByQuality(){
  var qualityEntries = [
    {quality: 'clean', label: 'Clean', cumulativeMinutes: [], totalMinutes: 0},
    {quality: 'almost', label: 'Almost', cumulativeMinutes: [], totalMinutes: 0},
    {quality: 'messy', label: 'Messy', cumulativeMinutes: [], totalMinutes: 0}
  ];
  // Decorate with the stored position so equal timestamps keep stored order
  var sortedSessions = state.sessions.map(function(session, storedIndex){
    return {session: session, storedIndex: storedIndex};
  }).sort(function(first, second){
    return (first.session.ts - second.session.ts) || (first.storedIndex - second.storedIndex);
  }).map(function(indexedSession){ return indexedSession.session; });
  sortedSessions.forEach(function(session){
    var quality = ['clean', 'almost', 'messy'].indexOf(session.quality) >= 0 ? session.quality : 'almost';
    qualityEntries.forEach(function(entry){
      if (entry.quality === quality) entry.totalMinutes += session.minutes || 0;
      entry.cumulativeMinutes.push(entry.totalMinutes);
    });
  });
  return {sortedSessions: sortedSessions, qualityEntries: qualityEntries};
}
function cumulativeMinutesByQualityChartSvg(){
  var cumulative = cumulativeMinutesByQuality();
  var sortedSessions = cumulative.sortedSessions;
  var width = 720, height = 220, left = 108, right = 204, top = 24, bottom = 28;
  var plotW = width - left - right, plotH = height - top - bottom;
  var topMinutes = 0;
  cumulative.qualityEntries.forEach(function(entry){
    entry.cumulativeMinutes.forEach(function(minutes){ if (minutes > topMinutes) topMinutes = minutes; });
  });
  topMinutes = topMinutes * 1.15 || 5;
  function xAt(i){ return sortedSessions.length === 1 ? left + plotW / 2 : left + plotW * i / (sortedSessions.length - 1); }
  function yAt(minutes){ return top + plotH - plotH * Math.min(minutes, topMinutes) / topMinutes; }
  var endLabels = cumulative.qualityEntries.map(function(entry){
    return {entry: entry, labelY: yAt(entry.totalMinutes)};
  }).sort(function(a, b){ return a.labelY - b.labelY; });
  endLabels.forEach(function(endLabel, i){
    if (i > 0) endLabel.labelY = Math.max(endLabel.labelY, endLabels[i - 1].labelY + 18);
  });
  for (var labelIndex = endLabels.length - 1; labelIndex >= 0; labelIndex--){
    endLabels[labelIndex].labelY = Math.min(endLabels[labelIndex].labelY, top + plotH);
    if (labelIndex < endLabels.length - 1) endLabels[labelIndex].labelY = Math.min(endLabels[labelIndex].labelY, endLabels[labelIndex + 1].labelY - 18);
  }
  var labelYByQuality = {};
  endLabels.forEach(function(endLabel){ labelYByQuality[endLabel.entry.quality] = endLabel.labelY; });
  var lines = cumulative.qualityEntries.map(function(entry){
    var color = sessionQualityColor(entry.quality);
    var points = entry.cumulativeMinutes.map(function(minutes, i){ return xAt(i).toFixed(1) + ',' + yAt(minutes).toFixed(1); }).join(' ');
    var dots = entry.cumulativeMinutes.map(function(minutes, i){
      var title = new Date(sortedSessions[i].ts).toLocaleString() + ' - ' + entry.label + ' - ' + formatMinutes(minutes);
      return '<circle cx="' + xAt(i).toFixed(1) + '" cy="' + yAt(minutes).toFixed(1) + '" r="4" fill="' + color + '"><title>' + esc(title) + '</title></circle>';
    }).join('');
    return '<polyline points="' + points + '" fill="none" stroke="' + color + '" stroke-width="2.5" stroke-linejoin="round"/>' + dots +
      '<text x="' + (left + plotW + 8) + '" y="' + labelYByQuality[entry.quality].toFixed(1) + '">' + esc(entry.label + ' - ' + formatMinutes(entry.totalMinutes)) + '</text>';
  }).join('');
  var grid = [0, 0.5, 1].map(function(f){
    var y = (top + plotH - plotH * f).toFixed(1);
    return '<line x1="' + left + '" y1="' + y + '" x2="' + (left + plotW) + '" y2="' + y + '" stroke="#35314d" stroke-width="1"/><text x="' + (left - 6) + '" y="' + (Number(y) + 4) + '" text-anchor="end">' + formatMinutes(topMinutes * f) + '</text>';
  }).join('');
  var frame = '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + plotH + '" fill="none" stroke="#eee" stroke-width="1"/>';
  var summary = cumulative.qualityEntries.map(function(entry){ return entry.label + ' ' + formatMinutes(entry.totalMinutes); }).join(', ');
  var ariaLabel = 'Cumulative minutes by quality from ' + progressDayLabel(new Date(sortedSessions[0].ts)) + ' to ' + progressDayLabel(new Date(sortedSessions[sortedSessions.length - 1].ts)) + ': ' + summary;
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="' + esc(ariaLabel) + '">' + grid + lines +
    '<text x="' + left + '" y="12">minutes</text>' +
    '<text x="' + left + '" y="' + (height - 8) + '">' + esc(progressDayLabel(new Date(sortedSessions[0].ts))) + '</text><text x="' + (left + plotW) + '" y="' + (height - 8) + '" text-anchor="end">' + esc(progressDayLabel(new Date(sortedSessions[sortedSessions.length - 1].ts))) + '</text>' + frame + '</svg>';
}
function masteryByCategoryChartSvg(){
  var width = 720, rowH = 28, left = 224, right = 240, top = 12, bottom = 12;
  var height = top + bottom + CATEGORIES.length * rowH;
  var plotW = width - left - right;
  var progresses = CATEGORIES.map(function(cat){ return categoryProgress(cat); });
  var rows = CATEGORIES.map(function(cat, i){
    var progress = progresses[i];
    var y = top + rowH * i + 5, barH = rowH - 10;
    var fillW = plotW * progress.averageScore / 100;
    var detail = progress.averageScore + '% - ' + progress.numMastered + ' of ' + progress.numExercises + ' mastered';
    return '<text x="' + (left - 8) + '" y="' + (y + barH / 2 + 4) + '" text-anchor="end">' + esc(cat.name) + '</text>' +
      '<rect x="' + left + '" y="' + y + '" width="' + plotW + '" height="' + barH + '" fill="#35314d"/>' +
      '<rect x="' + left + '" y="' + y + '" width="' + fillW.toFixed(1) + '" height="' + barH + '" fill="' + cat.color + '"><title>' + esc(cat.name + ' - ' + detail) + '</title></rect>' +
      '<text x="' + (left + plotW + 8) + '" y="' + (y + barH / 2 + 4) + '">' + detail + '</text>';
  }).join('');
  var frame = '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + (CATEGORIES.length * rowH) + '" fill="none" stroke="#eee" stroke-width="1"/>';
  var summary = CATEGORIES.map(function(cat, i){ var progress = progresses[i]; return cat.name + ' ' + progress.averageScore + ' percent, ' + progress.numMastered + ' of ' + progress.numExercises + ' mastered'; }).join(', ');
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="Average mastery by category: ' + esc(summary) + '">' + rows + frame + '</svg>';
}
function renderProgressGraphs(){
  var wrap = document.getElementById('progress-graphs');
  if (!wrap) return;
  var noSessionsHtml = '<p class="muted">No sessions yet. Press Start on any exercise when you begin practising.</p>';
  var minutesHtml = state.sessions.length ? practiceMinutesByDayChartSvg(lastFourteenDayTotals()) : noSessionsHtml;
  var qualityHtml = state.sessions.length ? sessionsByQualityChartSvg() : noSessionsHtml;
  var cumulativeHtml = state.sessions.length ? cumulativeMinutesByQualityChartSvg() : noSessionsHtml;
  wrap.innerHTML =
    '<div class="progress-chart"><h3>Practice minutes by day</h3>' + minutesHtml + '</div>' +
    '<div class="progress-chart"><h3>Sessions by quality</h3>' + qualityHtml + '</div>' +
    '<div class="progress-chart"><h3>Cumulative minutes by quality</h3>' + cumulativeHtml + '</div>' +
    '<div class="progress-chart"><h3>Average mastery by category</h3>' + masteryByCategoryChartSvg() + '</div>';
}
// --- Suggested next exercises ---
// Ranking: due for review first, then started but unmastered exercises by
// lowest score and oldest last session, then unstarted exercises spread
// across categories in curriculum order. Deterministic for a given history.
function suggestedNextExercises(){
  var result = [];
  function add(exercise, reason){
    if (result.length >= 5) return;
    if (result.some(function(s){ return s.exercise.id === exercise.id; })) return;
    result.push({exercise: exercise, reason: reason});
  }
  dueExercises().forEach(function(ex){ add(ex, dueLabel(ex)); });
  var started = EXERCISES.filter(function(ex){
    return sessionsFor(ex.id).length && !metrics(ex).mastered;
  }).map(function(ex){
    var list = sessionsFor(ex.id);
    return {exercise: ex, exerciseMetrics: metrics(ex), lastSessionTs: list[list.length - 1].ts};
  }).sort(function(a, b){
    if (a.exerciseMetrics.score !== b.exerciseMetrics.score) return a.exerciseMetrics.score - b.exerciseMetrics.score;
    if (a.lastSessionTs !== b.lastSessionTs) return a.lastSessionTs - b.lastSessionTs;
    return a.exercise._idx - b.exercise._idx;
  });
  started.forEach(function(s){ add(s.exercise, nextMilestone(s.exercise, s.exerciseMetrics)); });
  var addedInRound = true;
  while (result.length < 5 && addedInRound){
    addedInRound = false;
    CATEGORIES.forEach(function(cat){
      if (result.length >= 5) return;
      var nextUnstarted = EXERCISES.filter(function(ex){
        return inCategory(ex, cat.id) && !sessionsFor(ex.id).length;
      }).filter(function(ex){
        return !result.some(function(s){ return s.exercise.id === ex.id; });
      })[0];
      if (nextUnstarted){ add(nextUnstarted, 'Not started yet'); addedInRound = true; }
    });
  }
  EXERCISES.forEach(function(ex){
    if (!metrics(ex).mastered) add(ex, sessionsFor(ex.id).length ? nextMilestone(ex, metrics(ex)) : 'Not started yet');
  });
  EXERCISES.forEach(function(ex){ add(ex, 'Mastered'); });
  return result;
}
function renderSuggestions(){
  var wrap = document.getElementById('suggestions');
  if (!wrap) return;
  wrap.innerHTML = '';
  suggestedNextExercises().forEach(function(suggestion, index){
    var ex = suggestion.exercise;
    var cat = catById(ex.cat);
    var exerciseMetrics = metrics(ex);
    var item = document.createElement('li');
    var button = document.createElement('button');
    button.type = 'button';
    button.className = 'suggestion';
    button.style.setProperty('--accent', cat.color);
    button.innerHTML =
      '<span class="suggestion-rank">' + (index + 1) + '</span>' +
      '<span class="suggestion-main"><strong>' + esc(ex.title) + '</strong><small>' + esc(catNames(ex)) + ' - ' + esc(suggestion.reason) + '</small></span>' +
      '<span class="suggestion-meta">' + (exerciseMetrics.count ? exerciseMetrics.score + '% - ' + esc(exerciseMetrics.level) : 'Not started') + '<small>target ' + ex.targetBpm + ' bpm</small></span>';
    button.addEventListener('click', function(){ state.modalNavIds = []; state.modalNavPos = -1; openModal(ex.id); });
    item.appendChild(button);
    wrap.appendChild(item);
  });
}
// --- Review strip: spaced due queue and mixed review ---
function isDueForReview(ex){
  if (typeof state === 'undefined' || !state.sessions || typeof DUE_GAP_DAYS === 'undefined') return false;
  var ts = dueTs(ex);
  return ts !== null && ts <= Date.now() && !metrics(ex).mastered;
}
function dueExercises(){
  return EXERCISES.filter(isDueForReview).sort(function(a, b){ return dueTs(a) - dueTs(b); });
}
function shuffledCopy(list){
  var out = list.slice();
  for (var i = out.length - 1; i > 0; i--){
    var j = Math.floor(Math.random() * (i + 1));
    var tmp = out[i]; out[i] = out[j]; out[j] = tmp;
  }
  return out;
}
function buildMixedQueue(){
  var byCat = {};
  EXERCISES.forEach(function(ex){ if (!sessionsFor(ex.id).length) return; catsOf(ex).forEach(function(catId){ (byCat[catId] = byCat[catId] || []).push(ex); }); });
  var cats = shuffledCopy(Object.keys(byCat));
  cats.forEach(function(c){ byCat[c] = shuffledCopy(byCat[c]); });
  var queue = [], round = 0, added = true;
  while (queue.length < 5 && added){
    added = false;
    cats.forEach(function(c){
      if (queue.length < 5 && byCat[c][round] && queue.indexOf(byCat[c][round]) < 0){ queue.push(byCat[c][round]); added = true; }
    });
    round++;
  }
  return queue.map(function(ex){ return ex.id; });
}
function openMixedAt(pos){
  state.mixedPos = pos;
  state.modalNavIds = [];
  state.modalNavPos = -1;
  var id = state.mixedQueue[pos];
  if (id) openModal(id);
}
function renderReviewStrip(){
  var strip = document.getElementById('review-strip');
  if (!strip) return;
  strip.innerHTML = '';
  if (!state.options.interleave){ strip.hidden = true; return; }
  strip.hidden = false;
  var started = EXERCISES.some(function(ex){ return sessionsFor(ex.id).length > 0; });
  var btn = document.createElement('button');
  btn.type = 'button';
  btn.className = 'due-chip';
  btn.disabled = !started;
  if (state.mixedQueue.length){
    btn.textContent = 'Mixed review: exercise ' + (state.mixedPos + 1) + ' of ' + state.mixedQueue.length + ' - continue';
    btn.addEventListener('click', function(){ openMixedAt(state.mixedPos); });
  } else {
    btn.textContent = 'Start mixed review (5 exercises, mixed categories)';
    btn.addEventListener('click', function(){
      state.mixedQueue = buildMixedQueue();
      openMixedAt(0);
      renderReviewStrip();
    });
  }
  strip.appendChild(btn);
}
function renderAll(){
  syncView();
  renderPage();
  renderStats();
  renderCategoryDescriptions();
  renderHistory();
  renderSuggestions();
  renderLessons();
  renderReviewStrip();
}

// --- Modal ---
function fillModalMeta(ex){
  var m = metrics(ex);
  var preds = sessionsFor(ex.id).filter(function(s){ return s.prediction; });
  var calib = '';
  if (state.options.calibration && preds.length){
    var exact = preds.filter(function(s){ return s.prediction === s.quality; }).length;
    calib = '<span>Calibration <strong>' + exact + ' of ' + preds.length + ' exact</strong></span>';
  }
  var meta = document.getElementById('modal-meta');
  meta.innerHTML =
    '<span>Target tempo <strong>' + ex.targetBpm + ' bpm</strong></span>' +
    '<span>Best <strong>' + (m.bestBpm ? m.bestBpm + ' bpm' : 'none yet') + '</strong></span>' +
    '<span>Sessions <strong>' + m.count + '</strong></span>' +
    '<span>Mastery <strong>' + m.score + '% - ' + m.level + '</strong></span>' +
    (state.options.goals ? '<span><strong>' + esc(nextMilestone(ex, m)) + '</strong></span>' : '') +
    (state.options.spaced && m.count && !m.mastered ? '<span>' + dueLabel(ex) + '</span>' : '') +
    calib +
    (ex.criteria ? '<span style="flex-basis:100%">Mastery check: ' + ex.criteria + '</span>' : '');
  var bpmInput = document.getElementById('modal-bpm');
  if (document.activeElement !== bpmInput) bpmInput.value = suggestedBpm(ex);
  var fill = document.getElementById('modal-progress-fill');
  fill.style.width = m.score + '%';
  fill.style.background = catById(ex.cat).color;
  document.getElementById('modal-progress-pct').textContent = m.score + '%';
  fillModalProgress(ex, m);
}
function showModalExercise(){
  document.getElementById('modal-progress-view').hidden = true;
  document.getElementById('modal-exercise-view').hidden = false;
}
function showModalProgress(){
  var ex = exById(state.modalExerciseId);
  if (!ex) return;
  fillModalProgress(ex, metrics(ex));
  document.getElementById('modal-exercise-view').hidden = true;
  document.getElementById('modal-progress-view').hidden = false;
  document.getElementById('modal-progress-back').focus();
}
function sessionQualityColor(quality){
  if (quality === 'clean') return '#8d8';
  if (quality === 'messy') return '#f88';
  return '#99e';
}
function tempoChartSvg(ex, list, color, m){
  var width = 720, height = 220, left = 44, right = 12, top = 16, bottom = 28;
  var plotW = width - left - right, plotH = height - top - bottom;
  var topBpm = Math.max(ex.targetBpm || 0, m.bestBpm) * 1.15 || 100;
  function xAt(i){ return list.length === 1 ? left + plotW / 2 : left + plotW * i / (list.length - 1); }
  function yAt(bpm){ return top + plotH - plotH * Math.min(bpm, topBpm) / topBpm; }
  var points = list.map(function(s, i){ return xAt(i).toFixed(1) + ',' + yAt(s.bpm).toFixed(1); }).join(' ');
  var dots = list.map(function(s, i){
    return '<circle cx="' + xAt(i).toFixed(1) + '" cy="' + yAt(s.bpm).toFixed(1) + '" r="4" fill="' + sessionQualityColor(s.quality) + '"><title>' + esc(new Date(s.ts).toLocaleString()) + ' - ' + s.bpm + ' bpm (' + esc(s.quality) + ')</title></circle>';
  }).join('');
  var grid = [0, 0.5, 1].map(function(f){
    var bpm = Math.round(topBpm * f), y = (top + plotH - plotH * f).toFixed(1);
    return '<line x1="' + left + '" y1="' + y + '" x2="' + (width - right) + '" y2="' + y + '" stroke="#35314d" stroke-width="1"/><text x="' + (left - 6) + '" y="' + (Number(y) + 4) + '" text-anchor="end">' + bpm + '</text>';
  }).join('');
  var targetY = yAt(ex.targetBpm).toFixed(1);
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="Tempo by session, target ' + ex.targetBpm + ' bpm">' +
    grid +
    '<line x1="' + left + '" y1="' + targetY + '" x2="' + (width - right) + '" y2="' + targetY + '" stroke="#eee" stroke-width="1" stroke-dasharray="5 4"/><text x="' + (width - right) + '" y="' + (Number(targetY) - 5) + '" text-anchor="end">target ' + ex.targetBpm + '</text>' +
    (list.length > 1 ? '<polyline points="' + points + '" fill="none" stroke="' + color + '" stroke-width="2.5" stroke-linejoin="round"/>' : '') +
    dots +
    '<text x="' + left + '" y="' + (height - 8) + '">first session</text><text x="' + (width - right) + '" y="' + (height - 8) + '" text-anchor="end">latest session</text>' +
    '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + plotH + '" fill="none" stroke="#eee" stroke-width="1"/></svg>';
}
function minutesChartSvg(list, color){
  var width = 720, height = 220, left = 44, right = 12, top = 16, bottom = 28;
  var plotW = width - left - right, plotH = height - top - bottom;
  var topMinutes = 0;
  list.forEach(function(s){ if (s.minutes > topMinutes) topMinutes = s.minutes; });
  topMinutes = topMinutes * 1.15 || 5;
  var slot = plotW / list.length;
  var bars = list.map(function(s, i){
    var h = plotH * Math.min(s.minutes, topMinutes) / topMinutes;
    var x = left + slot * i + Math.min(6, slot * 0.2), w = Math.max(2, slot - 2 * Math.min(6, slot * 0.2));
    return '<rect x="' + x.toFixed(1) + '" y="' + (top + plotH - h).toFixed(1) + '" width="' + w.toFixed(1) + '" height="' + h.toFixed(1) + '" fill="' + sessionQualityColor(s.quality) + '"><title>' + esc(new Date(s.ts).toLocaleString()) + ' - ' + formatMinutes(s.minutes) + ' (' + esc(s.quality) + ')</title></rect>';
  }).join('');
  var grid = [0, 0.5, 1].map(function(f){
    var y = (top + plotH - plotH * f).toFixed(1);
    return '<line x1="' + left + '" y1="' + y + '" x2="' + (width - right) + '" y2="' + y + '" stroke="#35314d" stroke-width="1"/><text x="' + (left - 6) + '" y="' + (Number(y) + 4) + '" text-anchor="end">' + formatMinutes(topMinutes * f) + '</text>';
  }).join('');
  return '<svg viewBox="0 0 ' + width + ' ' + height + '" role="img" aria-label="Minutes by session">' + grid + bars +
    '<text x="' + left + '" y="' + (height - 8) + '">first session</text><text x="' + (width - right) + '" y="' + (height - 8) + '" text-anchor="end">latest session</text>' +
    '<rect x="' + left + '" y="' + top + '" width="' + plotW + '" height="' + plotH + '" fill="none" stroke="#eee" stroke-width="1"/></svg>';
}
function fillModalProgress(ex, m){
  document.getElementById('modal-progress-title').textContent = ex.title;
  document.getElementById('modal-progress-summary').innerHTML =
    '<span>Mastery <strong>' + m.score + '% - ' + m.level + '</strong></span>' +
    '<span>Sessions <strong>' + m.count + '</strong></span>' +
    '<span>Total practice <strong>' + formatMinutes(m.minutes) + '</strong></span>' +
    '<span>Best <strong>' + (m.bestBpm ? m.bestBpm + ' bpm' : 'none yet') + '</strong></span>' +
    '<span>Target tempo <strong>' + ex.targetBpm + ' bpm</strong></span>';
  var list = sessionsFor(ex.id).slice().sort(function(a, b){ return a.ts - b.ts; });
  var charts = document.getElementById('modal-progress-charts');
  if (!list.length){
    charts.innerHTML = '';
  } else {
    var color = catById(ex.cat).color;
    charts.innerHTML =
      '<div class="progress-chart"><h3>Tempo by session</h3>' + tempoChartSvg(ex, list, color, m) + '</div>' +
      '<div class="progress-chart"><h3>Minutes by session</h3>' + minutesChartSvg(list, color) + '</div>';
  }
  var hist = document.getElementById('modal-history');
  if (!list.length){ hist.innerHTML = 'No sessions logged for this exercise yet.'; }
  else {
    hist.innerHTML = '<h3>Practice sessions</h3><ul>' + list.slice().reverse().map(function(s){
      return '<li>' + formatMinutes(s.minutes) + ' at ' + s.bpm + ' bpm (' + s.quality + ')' + esc(sessionExtrasHtml(s)) + ' - ' + new Date(s.ts).toLocaleString() + '</li>';
    }).join('') + '</ul>';
  }
}
function updateFingeringRevealBtn(ex){
  var btn = document.getElementById('modal-fingering-reveal');
  btn.hidden = !(ex && fingeringFaded(ex));
}
function updateMixedNextBtn(){
  var btn = document.getElementById('modal-mixed-next');
  var active = state.options.interleave && state.mixedQueue.length > 1 && state.mixedPos < state.mixedQueue.length - 1 &&
    state.mixedQueue[state.mixedPos] === state.modalExerciseId;
  btn.hidden = !active;
  if (active) btn.textContent = 'Next mixed exercise (' + (state.mixedPos + 2) + ' of ' + state.mixedQueue.length + ')';
}
function applyLoop(){
  var holder = document.getElementById('modal-staff');
  var controls = document.getElementById('loop-controls');
  var bars = [];
  for (var i = 0; i < holder.children.length; i++){
    if (holder.children[i].querySelector('svg')) bars.push(holder.children[i]);
  }
  controls.hidden = !(state.options.loop && bars.length);
  if (!bars.length) return;
  if (state.loopIndex > bars.length - 1) state.loopIndex = bars.length - 1;
  if (state.loopIndex < 0) state.loopIndex = 0;
  bars.forEach(function(bar, i){
    bar.classList.toggle('loop-active', state.options.loop && i === state.loopIndex);
    bar.classList.toggle('loop-dim', state.options.loop && i !== state.loopIndex);
  });
  document.getElementById('loop-label').textContent = 'Bar ' + (state.loopIndex + 1) + ' of ' + bars.length;
  document.getElementById('loop-prev').disabled = state.loopIndex <= 0;
  document.getElementById('loop-next').disabled = state.loopIndex >= bars.length - 1;
}
function renderModalStaff(ex){
  var holder = document.getElementById('modal-staff');
  holder.innerHTML = '';
  if (recallActive(ex)){
    holder.appendChild(recallPlaceholder(ex, function(){ renderModalStaff(ex); }));
  } else {
    renderNotation(holder, ex, Math.min(780, holder.clientWidth || 700));
  }
  updateFingeringRevealBtn(ex);
  applyLoop();
}
function syncModalNav(){
  var ids = state.modalNavIds || [];
  var pos = state.modalNavPos;
  var hasNav = pos >= 0 && ids.length > 1;
  var prev = document.getElementById('modal-prev');
  var next = document.getElementById('modal-next');
  var row = document.getElementById('modal-nav-row');
  var counter = document.getElementById('modal-nav-counter');
  prev.hidden = !hasNav;
  next.hidden = !hasNav;
  row.hidden = !hasNav;
  if (!hasNav) return;
  prev.disabled = pos <= 0;
  next.disabled = pos >= ids.length - 1;
  counter.textContent = 'Exercise ' + (pos + 1) + ' of ' + ids.length;
}
function showModalExerciseAt(pos){
  var ids = state.modalNavIds || [];
  if (pos < 0 || pos >= ids.length) return;
  openModal(ids[pos], true);
}
function openModal(exId, keepFocus){
  var ex = exById(exId);
  if (!ex) return;
  state.modalExerciseId = exId;
  state.modalNavPos = (state.modalNavIds || []).indexOf(exId);
  syncModalNav();
  var cat = catById(ex.cat);
  document.getElementById('modal-cat').innerHTML = tagsHtml(ex) + (ex.keyRoot === null ? ' - Technique' : ' - ' + ROOTS[ex.keyRoot].name + ' key');
  document.getElementById('modal-title').textContent = ex.title;
  var modalDesc = document.getElementById('modal-desc');
  modalDesc.textContent = ex.desc;
  linkifyChordNames(modalDesc, ex);
  var sourceEl = document.getElementById('modal-source');
  sourceEl.hidden = !ex.source;
  if (ex.source) sourceEl.innerHTML = sourceHtml(ex);
  document.getElementById('modal-practice-btn').setAttribute('data-practice-ex-id', exId);
  document.getElementById('modal-stop-buttons').setAttribute('data-practice-ex-id', exId);
  document.getElementById('modal-cancel-btn').setAttribute('data-practice-ex-id', exId);
  document.getElementById('modal-listen-btn').setAttribute('data-listen-ex-id', exId);
  if (practiceTimer && practiceTimer.exId !== exId) cancelPracticeTimer(practiceTimer.exId);
  stopPlayback();
  refreshPracticeTimerButtons();
  document.getElementById('modal-backdrop').hidden = false;
  state.loopIndex = 0;
  document.getElementById('calibration-row').hidden = !state.options.calibration;
  document.getElementById('modal-note').value = '';
  var predInputs = document.querySelectorAll('input[name="predict"]');
  for (var pi = 0; pi < predInputs.length; pi++) predInputs[pi].checked = false;
  // Render after the modal is visible so the width is measurable.
  requestAnimationFrame(function(){
    renderModalStaff(ex);
  });
  showModalExercise();
  fillModalMeta(ex);
  updateMixedNextBtn();
  if (!keepFocus) document.getElementById('modal-close').focus();
}
function closeModal(){
  closeChordDiagram();
  if (practiceTimer) cancelPracticeTimer(practiceTimer.exId);
  stopPlayback();
  document.getElementById('modal-backdrop').hidden = true;
  state.modalExerciseId = null;
}
// --- Lesson overlay: one exercise at a time, edge arrows and arrow keys ---
function renderLessons(){
  var wrap = document.getElementById('lesson-cards') || document.getElementById('lesson-plans');
  if (!wrap) return;
  wrap.innerHTML = '';
  LESSONS.forEach(function(lesson, index){
    var items = lessonExercises(lesson);
    var card = document.createElement('button');
    card.type = 'button';
    card.className = 'lesson-card';
    card.style.setProperty('--accent', CATEGORIES[index % CATEGORIES.length].color);
    card.innerHTML =
      '<h3>' + esc(lesson.title) + '</h3>' +
      '<p>' + esc(lesson.focus) + '</p>' +
      '<span class="lesson-meta">' + items.length + ' exercises, ' + lesson.steps.length + ' steps - browse the exercises</span>';
    card.addEventListener('click', function(){ enterLessonList(lesson.id); });
    wrap.appendChild(card);
  });
}
function openLesson(lessonIdParam, pos){
  var lesson = lessonById(lessonIdParam);
  if (!lesson || !lessonExercises(lesson).length) return;
  state.lessonId = lessonIdParam;
  state.lessonPos = pos || 0;
  stopPlayback();
  document.getElementById('lesson-overlay').hidden = false;
  renderLessonOverlay();
  document.getElementById('lesson-close').focus();
}
function currentLessonExercise(){
  var lesson = lessonById(state.lessonId);
  if (!lesson) return null;
  var items = lessonExercises(lesson);
  return items[state.lessonPos] ? items[state.lessonPos].exercise : null;
}
function cancelLessonRun(forExId){
  if (practiceTimer && practiceTimer.exId !== forExId) cancelPracticeTimer(practiceTimer.exId);
}
function closeLessonOverlay(){
  closeChordDiagram();
  if (practiceTimer) cancelPracticeTimer(practiceTimer.exId);
  stopPlayback();
  document.getElementById('lesson-overlay').hidden = true;
  state.lessonId = null;
}
function showLessonExercise(pos){
  var lesson = lessonById(state.lessonId);
  if (!lesson) return;
  var items = lessonExercises(lesson);
  state.lessonPos = Math.max(0, Math.min(pos, items.length - 1));
  cancelLessonRun(items[state.lessonPos].exercise.id);
  stopPlayback();
  renderLessonOverlay();
}
function renderLessonOverlay(){
  var lesson = lessonById(state.lessonId);
  var overlay = document.getElementById('lesson-overlay');
  if (!lesson || overlay.hidden) return;
  var items = lessonExercises(lesson);
  if (!items.length) return;
  if (state.lessonPos > items.length - 1) state.lessonPos = items.length - 1;
  if (state.lessonPos < 0) state.lessonPos = 0;
  var item = items[state.lessonPos];
  var ex = item.exercise;
  document.getElementById('lesson-overlay-eyebrow').textContent = lesson.title + ' - Step ' + (lesson.steps.indexOf(item.step) + 1) + ' of ' + lesson.steps.length;
  document.getElementById('lesson-overlay-cats').innerHTML = tagsHtml(ex);
  document.getElementById('lesson-overlay-title').textContent = ex.title;
  var lessonStepEl = document.getElementById('lesson-overlay-step');
  lessonStepEl.textContent = item.step.text;
  linkifyChordNames(lessonStepEl, ex);
  var lessonDescEl = document.getElementById('lesson-overlay-desc');
  lessonDescEl.textContent = ex.desc;
  linkifyChordNames(lessonDescEl, ex);
  document.getElementById('lesson-overlay-counter').textContent = 'Exercise ' + (state.lessonPos + 1) + ' of ' + items.length + ' - target ' + ex.targetBpm + ' bpm';
  document.getElementById('lesson-practice-btn').setAttribute('data-practice-ex-id', ex.id);
  document.getElementById('lesson-stop-buttons').setAttribute('data-practice-ex-id', ex.id);
  document.getElementById('lesson-cancel-btn').setAttribute('data-practice-ex-id', ex.id);
  document.getElementById('lesson-listen-btn').setAttribute('data-listen-ex-id', ex.id);
  var bpmInput = document.getElementById('lesson-bpm');
  if (document.activeElement !== bpmInput) bpmInput.value = suggestedBpm(ex);
  refreshPracticeTimerButtons();
  document.getElementById('lesson-prev').disabled = state.lessonPos <= 0;
  document.getElementById('lesson-next').disabled = state.lessonPos >= items.length - 1;
  var holder = document.getElementById('lesson-staff');
  holder.innerHTML = '';
  renderNotation(holder, ex, Math.min(840, holder.clientWidth || 760));
}
function readModalSession(ex, quality){
  var bpm = parseInt(document.getElementById('modal-bpm').value, 10);
  if (isNaN(bpm)) bpm = suggestedBpm(ex);
  var extra = null;
  if (state.options.calibration){
    extra = {};
    var pred = document.querySelector('input[name="predict"]:checked');
    if (pred) extra.prediction = pred.value;
    extra.note = document.getElementById('modal-note').value.trim();
  }
  return {bpm: bpm, quality: quality || 'clean', extra: extra};
}
function readLessonSession(ex, quality){
  var bpm = parseInt(document.getElementById('lesson-bpm').value, 10);
  if (isNaN(bpm)) bpm = suggestedBpm(ex);
  return {bpm: bpm, quality: quality || 'clean', extra: null};
}

function importedSessions(data){
  var list = null;
  if (Array.isArray(data)) list = data;
  else if (data && Array.isArray(data.sessions)) list = data.sessions;
  if (!list) return null;
  var sessions = [];
  list.forEach(function(s, i){
    if (!s || typeof s !== 'object' || !exById(s.exId)) return;
    if (typeof s.ts !== 'number' || !isFinite(s.ts) || typeof s.minutes !== 'number' || !isFinite(s.minutes) || s.minutes <= 0) return;
    var session = {
      id: (typeof s.id === 'string' && s.id) ? s.id : 's' + s.ts + '-' + i,
      exId: s.exId,
      ts: s.ts,
      minutes: s.minutes,
      bpm: clampBpm(s.bpm),
      quality: Object.prototype.hasOwnProperty.call(QUALITY_WEIGHT, s.quality) ? s.quality : 'clean'
    };
    if (typeof s.prediction === 'string' && s.prediction) session.prediction = s.prediction;
    if (typeof s.note === 'string' && s.note) session.note = s.note;
    sessions.push(session);
  });
  return sessions;
}
// Merge incoming sessions into local ones for cross-machine sync. A
// session counts as already present when its id matches, or when its
// fingerprint (exercise, timestamp, minutes, tempo, quality and extras)
// matches, which also catches sessions whose id was generated while
// importing a file that carried none. The result runs in time order.
function sessionFingerprint(session){
  return [session.exId, session.ts, session.minutes, session.bpm, session.quality, session.prediction || '', session.note || ''].join('|');
}
function mergeSessions(local, incoming){
  var seenIds = {}, seenFingerprints = {}, merged = local.slice();
  local.forEach(function(session){
    if (session.id) seenIds[session.id] = true;
    seenFingerprints[sessionFingerprint(session)] = true;
  });
  var added = 0;
  incoming.forEach(function(session){
    if (session.id && seenIds[session.id]) return;
    if (seenFingerprints[sessionFingerprint(session)]) return;
    merged.push(session);
    added++;
    if (session.id) seenIds[session.id] = true;
    seenFingerprints[sessionFingerprint(session)] = true;
  });
  merged.sort(function(first, second){ return first.ts - second.ts; });
  return {sessions: merged, added: added, skipped: incoming.length - added};
}
var pendingImportSessions = null;
function importModeSelected(){
  var checked = document.querySelector('input[name="import-mode"]:checked');
  return checked ? checked.value : 'merge';
}
function updateImportDialogDetail(){
  if (!pendingImportSessions) return;
  var detail = document.getElementById('import-dialog-detail');
  if (importModeSelected() === 'merge'){
    var preview = mergeSessions(state.sessions, pendingImportSessions);
    detail.textContent = 'Keep your ' + state.sessions.length + ' local sessions and add ' + preview.added + ' new sessions from the file. ' + preview.skipped + ' sessions are already present and will be skipped. You will have ' + preview.sessions.length + ' sessions.';
  } else {
    detail.textContent = 'Erase your ' + state.sessions.length + ' local sessions and use only the ' + pendingImportSessions.length + ' sessions from the file. This cannot be undone.';
  }
}
function openImportDialog(sessions){
  pendingImportSessions = sessions;
  document.getElementById('import-summary').textContent = 'The file contains ' + sessions.length + ' valid sessions. This browser already stores ' + state.sessions.length + ' sessions.';
  var mergeRadio = document.querySelector('input[name="import-mode"][value="merge"]');
  if (mergeRadio) mergeRadio.checked = true;
  updateImportDialogDetail();
  document.getElementById('import-backdrop').hidden = false;
  document.getElementById('import-confirm-btn').focus();
}
function closeImportDialog(cancelled){
  document.getElementById('import-backdrop').hidden = true;
  pendingImportSessions = null;
  if (cancelled) document.getElementById('import-status').textContent = 'Import cancelled.';
}
function applyImport(){
  if (!pendingImportSessions) return;
  var incoming = pendingImportSessions;
  var message;
  if (importModeSelected() === 'merge'){
    var preview = mergeSessions(state.sessions, incoming);
    state.sessions = preview.sessions;
    message = 'Imported ' + incoming.length + ' sessions. Added ' + preview.added + ' new sessions and skipped ' + preview.skipped + ' already present. You now have ' + preview.sessions.length + ' sessions.';
  } else {
    var replacedCount = state.sessions.length;
    state.sessions = incoming;
    message = 'Imported ' + incoming.length + ' sessions. Replaced ' + replacedCount + ' local sessions.';
  }
  pendingImportSessions = null;
  document.getElementById('import-backdrop').hidden = true;
  state.mixedQueue = [];
  state.mixedPos = 0;
  saveState();
  renderAll();
  document.getElementById('import-status').textContent = message;
}
// --- Init ---
function init(){
  loadState();
  var fingeringToggles = document.querySelectorAll('.fingering-toggle');
  function syncFingeringToggles(){
    fingeringToggles.forEach(function(toggle){ toggle.checked = state.showFingering; });
  }
  syncFingeringToggles();
  fingeringToggles.forEach(function(toggle){
    toggle.addEventListener('change', function(){
      state.showFingering = toggle.checked;
      saveState();
      syncFingeringToggles();
      document.querySelectorAll('.staff').forEach(function(el){
        el.dataset.rendered = '';
        renderCardNotation(el);
      });
      if (state.modalExerciseId){
        var ex = exById(state.modalExerciseId);
        renderModalStaff(ex);
      }
      if (state.lessonId) renderLessonOverlay();
    });
  });
  var cueInput = document.getElementById('cue-input');
  cueInput.value = state.options.cueText || '';
  function syncGoalUI(){
    cueInput.disabled = !state.options.goals;
    renderCueLine();
  }
  document.querySelectorAll('[data-option]').forEach(function(input){
    var key = input.getAttribute('data-option');
    input.checked = !!state.options[key];
    input.addEventListener('change', function(){
      state.options[key] = input.checked;
      saveState();
      syncGoalUI();
      renderAll();
      if (state.modalExerciseId){
        document.getElementById('calibration-row').hidden = !state.options.calibration;
        renderModalStaff(exById(state.modalExerciseId));
        updateMixedNextBtn();
      }
    });
  });
  var metronomeVolumeInput = document.getElementById('metronome-volume');
  if (metronomeVolumeInput){
    syncMetronomeVolumeUI();
    metronomeVolumeInput.addEventListener('input', function(){
      state.metronomeVolume = Math.max(0, Math.min(100, parseInt(metronomeVolumeInput.value, 10) || 0)) / 100;
      syncMetronomeVolumeUI();
      applyMetronomeVolume();
    });
    metronomeVolumeInput.addEventListener('change', saveState);
  }
  var sessionToast = document.getElementById('session-toast');
  if (sessionToast) sessionToast.addEventListener('click', hideSessionToast);
  cueInput.addEventListener('input', function(){
    state.options.cueText = cueInput.value;
    saveState();
    renderCueLine();
  });
  syncGoalUI();
  var keyFilter = document.getElementById('key-filter');
  keyFilter.innerHTML = '<option value="all">All keys</option><option value="technique">Technique (no key)</option>' +
    ROOTS.map(function(r){ return '<option value="' + r.pc + '">' + r.name + ' - all exercises in ' + r.name + '</option>'; }).join('');
  keyFilter.addEventListener('change', function(){ state.key = keyFilter.value; state.page = 1; renderPage(); });
  document.getElementById('sort-select').addEventListener('change', function(ev){
    state.sort = ev.target.value; state.page = 1; renderPage();
  });
  var searchTimer = null;
  document.getElementById('search').addEventListener('input', function(ev){
    syncSearchUI(ev.target.value);
    var globalSync = document.getElementById('global-search');
    if (globalSync) globalSync.value = ev.target.value;
    clearTimeout(searchTimer);
    searchTimer = setTimeout(function(){ state.q = ev.target.value.trim(); state.page = 1; renderPage(); }, 160);
  });
  document.getElementById('search-clear').addEventListener('click', function(){
    var search = document.getElementById('search');
    search.value = '';
    var globalClear = document.getElementById('global-search');
    if (globalClear) globalClear.value = '';
    state.q = '';
    state.page = 1;
    renderPage();
    search.focus();
  });
  var globalSearch = document.getElementById('global-search');
  var globalSearchTimer = null;
  globalSearch.addEventListener('input', function(ev){
    var value = ev.target.value;
    clearTimeout(globalSearchTimer);
    globalSearchTimer = setTimeout(function(){
      var search = document.getElementById('search');
      if (state.view !== 'category' || state.cat !== 'all' || isLessonList()) enterCategory('all');
      search.value = value;
      state.q = value.trim();
      state.page = 1;
      syncSearchUI(value);
      renderPage();
      search.focus();
      try { search.setSelectionRange(search.value.length, search.value.length); } catch(e){}
    }, 160);
  });
  document.getElementById('category-back').addEventListener('click', backFromList);
  window.addEventListener('hashchange', viewFromHash);
  document.getElementById('modal-close').addEventListener('click', closeModal);
  document.getElementById('modal-progress-btn').addEventListener('click', showModalProgress);
  document.getElementById('modal-progress-back').addEventListener('click', showModalExercise);
  document.getElementById('chord-diagram-close').addEventListener('click', closeChordDiagram);
  document.getElementById('chord-diagram-backdrop').addEventListener('click', function(ev){
    if (ev.target.id === 'chord-diagram-backdrop') closeChordDiagram();
  });
  document.getElementById('modal-backdrop').addEventListener('click', function(ev){
    if (ev.target.id === 'modal-backdrop') closeModal();
  });
  document.addEventListener('keydown', function(ev){
    if (ev.key === 'Escape'){
      if (!document.getElementById('import-backdrop').hidden){ closeImportDialog(true); return; }
      if (!document.getElementById('chord-diagram-backdrop').hidden){ closeChordDiagram(); return; }
      if (state.lessonId && !document.getElementById('lesson-overlay').hidden) closeLessonOverlay();
      else if (state.modalExerciseId) closeModal();
      return;
    }
    var tag = ev.target && ev.target.tagName;
    if (tag === 'INPUT' || tag === 'SELECT' || tag === 'TEXTAREA') return;
    if (state.lessonId && !document.getElementById('lesson-overlay').hidden){
      if (ev.key === 'ArrowRight'){ ev.preventDefault(); showLessonExercise(state.lessonPos + 1); }
      else if (ev.key === 'ArrowLeft'){ ev.preventDefault(); showLessonExercise(state.lessonPos - 1); }
      return;
    }
    if (state.modalExerciseId && state.modalNavPos >= 0 && !document.getElementById('modal-backdrop').hidden){
      if (ev.key === 'ArrowRight'){ ev.preventDefault(); showModalExerciseAt(state.modalNavPos + 1); }
      else if (ev.key === 'ArrowLeft'){ ev.preventDefault(); showModalExerciseAt(state.modalNavPos - 1); }
    }
  });
  document.getElementById('modal-prev').addEventListener('click', function(){ showModalExerciseAt(state.modalNavPos - 1); });
  document.getElementById('modal-next').addEventListener('click', function(){ showModalExerciseAt(state.modalNavPos + 1); });
  document.getElementById('lesson-prev').addEventListener('click', function(){ showLessonExercise(state.lessonPos - 1); });
  document.getElementById('lesson-next').addEventListener('click', function(){ showLessonExercise(state.lessonPos + 1); });
  document.getElementById('lesson-close').addEventListener('click', closeLessonOverlay);
  document.getElementById('lesson-overlay').addEventListener('click', function(ev){
    if (ev.target.id === 'lesson-overlay') closeLessonOverlay();
  });
  document.getElementById('lesson-practice-btn').addEventListener('click', function(ev){
    var ex = currentLessonExercise();
    if (!ex) return;
    var btn = ev.currentTarget;
    var result = togglePracticeTimer(ex.id, function(){
      return readLessonSession(ex);
    });
    if (result && !result.started) showPracticeLogged(btn, result.minutes);
  });
  document.querySelectorAll('#lesson-stop-buttons [data-stop-quality]').forEach(function(btn){
    btn.addEventListener('click', function(){
      var ex = currentLessonExercise();
      if (!ex) return;
      var quality = btn.getAttribute('data-stop-quality');
      var result = togglePracticeTimer(ex.id, function(){
        return readLessonSession(ex, quality);
      });
      if (result && !result.started) showPracticeLogged(document.getElementById('lesson-practice-btn'), result.minutes);
    });
  });
  document.getElementById('lesson-cancel-btn').addEventListener('click', function(){
    var ex = currentLessonExercise();
    if (!ex) return;
    if (cancelPracticeTimer(ex.id)) showPracticeCancelled(document.getElementById('lesson-practice-btn'));
  });
  document.getElementById('lesson-listen-btn').addEventListener('click', function(){
    var ex = currentLessonExercise();
    if (!ex) return;
    var bpm = parseInt(document.getElementById('lesson-bpm').value, 10);
    if (isNaN(bpm)) bpm = suggestedBpm(ex);
    toggleListen(ex, bpm, ex.events, document.getElementById('lesson-staff'));
  });
  document.getElementById('modal-practice-btn').addEventListener('click', function(ev){
    var ex = exById(state.modalExerciseId);
    if (!ex) return;
    var btn = ev.currentTarget;
    var result = togglePracticeTimer(ex.id, function(){
      return readModalSession(ex);
    });
    if (result && !result.started) showPracticeLogged(btn, result.minutes);
  });
  document.querySelectorAll('[data-stop-quality]').forEach(function(btn){
    btn.addEventListener('click', function(){
      var ex = exById(state.modalExerciseId);
      if (!ex) return;
      var quality = btn.getAttribute('data-stop-quality');
      var result = togglePracticeTimer(ex.id, function(){
        return readModalSession(ex, quality);
      });
      if (result && !result.started) showPracticeLogged(document.getElementById('modal-practice-btn'), result.minutes);
    });
  });
  document.getElementById('modal-cancel-btn').addEventListener('click', function(){
    var ex = exById(state.modalExerciseId);
    if (!ex) return;
    if (cancelPracticeTimer(ex.id)) showPracticeCancelled(document.getElementById('modal-practice-btn'));
  });
  document.getElementById('modal-listen-btn').addEventListener('click', function(){
    var ex = exById(state.modalExerciseId);
    if (!ex) return;
    var bpm = parseInt(document.getElementById('modal-bpm').value, 10);
    if (isNaN(bpm)) bpm = suggestedBpm(ex);
    toggleListen(ex, bpm, modalListenEvents(ex), document.getElementById('modal-staff'));
  });
  document.getElementById('loop-prev').addEventListener('click', function(){ state.loopIndex--; applyLoop(); });
  document.getElementById('loop-next').addEventListener('click', function(){ state.loopIndex++; applyLoop(); });
  document.getElementById('modal-mixed-next').addEventListener('click', function(){
    openMixedAt(state.mixedPos + 1);
    renderReviewStrip();
  });
  document.getElementById('modal-fingering-reveal').addEventListener('click', function(){
    var ex = exById(state.modalExerciseId);
    if (!ex) return;
    state.fingeringReveal[ex.id] = true;
    renderModalStaff(ex);
    var card = document.querySelector('.card[data-ex-id="' + ex.id + '"]');
    if (card){
      var staff = card.querySelector('[data-field="staff"]');
      if (staff){ staff.dataset.rendered = ''; renderCardNotation(staff); }
    }
  });
  document.getElementById('modal-undo').addEventListener('click', function(){
    if (!state.modalExerciseId) return;
    undoLastFor(state.modalExerciseId);
    refreshAfterLog(state.modalExerciseId);
  });
  document.getElementById('reset-btn').addEventListener('click', function(){
    if (confirm('Erase all logged practice sessions? This cannot be undone.')) {
      state.sessions = [];
      state.mixedQueue = [];
      state.mixedPos = 0;
      saveState();
      renderAll();
      document.getElementById('import-status').textContent = '';
    }
  });
  document.getElementById('export-btn').addEventListener('click', function(){
    var blob = new Blob([JSON.stringify({exportedAt: new Date().toISOString(), sessions: state.sessions}, null, 2)], {type:'application/json'});
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = 'myelinator-progress.json';
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(function(){ URL.revokeObjectURL(url); }, 500);
  });
  var importBtn = document.getElementById('import-btn');
  var importFile = document.getElementById('import-file');
  var importStatus = document.getElementById('import-status');
  importBtn.addEventListener('click', function(){ importFile.click(); });
  importFile.addEventListener('change', function(){
    var file = importFile.files && importFile.files[0];
    importFile.value = '';
    if (!file) return;
    var reader = new FileReader();
    reader.onload = function(){
      var sessions = null;
      try { sessions = importedSessions(JSON.parse(reader.result)); } catch(e){}
      if (!sessions) {
        importStatus.textContent = 'Import failed. Choose a progress file created by Export progress.';
        return;
      }
      if (!sessions.length) {
        importStatus.textContent = 'Import failed. No valid sessions were found in that file.';
        return;
      }
      openImportDialog(sessions);
    };
    reader.onerror = function(){
      importStatus.textContent = 'Import failed. Choose a progress file created by Export progress.';
    };
    reader.readAsText(file);
  });
  document.querySelectorAll('input[name="import-mode"]').forEach(function(radio){
    radio.addEventListener('change', updateImportDialogDetail);
  });
  document.getElementById('import-confirm-btn').addEventListener('click', applyImport);
  document.getElementById('import-cancel-btn').addEventListener('click', function(){ closeImportDialog(true); });
  document.getElementById('import-backdrop').addEventListener('click', function(ev){
    if (ev.target.id === 'import-backdrop') closeImportDialog(true);
  });
  var resizeTimer = null;
  window.addEventListener('resize', function(){
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(function(){
      document.querySelectorAll('.staff').forEach(function(el){
        el.dataset.rendered = '';
        renderCardNotation(el);
      });
    }, 250);
  });
  renderAll();
  viewFromHash();
}
document.addEventListener('DOMContentLoaded', init);
