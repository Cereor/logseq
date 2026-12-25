/**
 * Connector routing for line shapes.
 *
 * Deliberately free of imports so the geometry can be exercised on its own.
 *
 * `straight`, `curved` and `elbow` all stay inside the bounding box of the two
 * endpoints, which matters: a shape's SVG is only given 64 screen pixels of
 * overdraw around its bounds, so anything further out risks being clipped.
 * `arc` is the exception -- it bows outside by design, which is why the line
 * shape renders with `overflow: visible`.
 */

export type ArrowStyle = 'straight' | 'curved' | 'elbow' | 'arc'

export const ARROW_STYLES: ArrowStyle[] = ['straight', 'curved', 'elbow', 'arc']

export const DEFAULT_ARROW_STYLE: ArrowStyle = 'straight'

/** Corner radius of an elbow connector, in shape units. */
const ELBOW_RADIUS = 10

/** How far an arc bows away from the chord, as a fraction of its length. */
const ARC_BOW_RATIO = 0.22

/** Cap on the bow so long arcs do not swing absurdly wide. */
const ARC_MAX_BOW = 72

export interface ArrowGeometry {
  /** SVG path data for the connector. */
  path: string
  /** Point the arrowhead at `start` should open towards. */
  startRef: number[]
  /** Point the arrowhead at `end` should open towards. */
  endRef: number[]
}

const round = (n: number) => Math.round(n * 100) / 100

const pt = (p: number[]) => `${round(p[0])},${round(p[1])}`

const dist = (a: number[], b: number[]) => Math.hypot(b[0] - a[0], b[1] - a[1])

const near = (a: number[], b: number[]) => dist(a, b) < 0.01

/** The point `d` units from `from` along the direction of `to`. */
const towards = (from: number[], to: number[], d: number) => {
  const len = dist(from, to)
  if (len === 0) return [from[0], from[1]]
  return [from[0] + ((to[0] - from[0]) / len) * d, from[1] + ((to[1] - from[1]) / len) * d]
}

/**
 * Keep a reference point usable: if it has collapsed onto the tip it carries no
 * direction, so fall back to the opposite end of the connector.
 */
const refOr = (ref: number[], tip: number[], fallback: number[]) =>
  near(ref, tip) ? fallback : ref

const dedupe = (points: number[][]) =>
  points.filter((p, i) => i === 0 || !near(p, points[i - 1]))

/**
 * The waypoints an elbow turns through, which double as the control points of a
 * curved connector -- both leave their endpoint along the dominant axis.
 */
function midWaypoints(start: number[], end: number[]) {
  const dx = end[0] - start[0]
  const dy = end[1] - start[1]
  const horizontal = Math.abs(dx) >= Math.abs(dy)
  return horizontal
    ? [
        [start[0] + dx / 2, start[1]],
        [end[0] - dx / 2, end[1]],
      ]
    : [
        [start[0], start[1] + dy / 2],
        [end[0], end[1] - dy / 2],
      ]
}

/** A polyline whose interior corners are rounded off with quadratic arcs. */
function roundedPolyline(points: number[][], radius: number) {
  if (points.length < 2) return ''

  const parts = [`M ${pt(points[0])}`]

  for (let i = 1; i < points.length - 1; i++) {
    const prev = points[i - 1]
    const corner = points[i]
    const next = points[i + 1]
    const r = Math.min(radius, dist(prev, corner) / 2, dist(corner, next) / 2)

    if (r < 0.5) {
      parts.push(`L ${pt(corner)}`)
      continue
    }

    parts.push(`L ${pt(towards(corner, prev, r))}`)
    parts.push(`Q ${pt(corner)} ${pt(towards(corner, next, r))}`)
  }

  parts.push(`L ${pt(points[points.length - 1])}`)

  return parts.join(' ')
}

function straightGeometry(start: number[], end: number[]): ArrowGeometry {
  return {
    path: `M ${pt(start)} L ${pt(end)}`,
    startRef: end,
    endRef: start,
  }
}

function curvedGeometry(start: number[], end: number[]): ArrowGeometry {
  const [c1, c2] = midWaypoints(start, end)
  return {
    path: `M ${pt(start)} C ${pt(c1)} ${pt(c2)} ${pt(end)}`,
    startRef: refOr(c1, start, end),
    endRef: refOr(c2, end, start),
  }
}

function elbowGeometry(start: number[], end: number[]): ArrowGeometry {
  const points = dedupe([start, ...midWaypoints(start, end), end])

  // Every waypoint collapsed onto the start, so there is no corner to turn.
  if (points.length < 2) return straightGeometry(start, end)

  return {
    path: roundedPolyline(points, ELBOW_RADIUS),
    startRef: refOr(points[1] ?? end, start, end),
    endRef: refOr(points[points.length - 2] ?? start, end, start),
  }
}

function arcGeometry(start: number[], end: number[]): ArrowGeometry {
  const dx = end[0] - start[0]
  const dy = end[1] - start[1]
  const length = Math.hypot(dx, dy)

  if (length === 0) return straightGeometry(start, end)

  // Bowing along the left-hand normal of the chord means a connector drawn the
  // other way round bows the opposite side, so a pair between the same two
  // shapes separates instead of overlapping.
  const bow = Math.min(length * ARC_BOW_RATIO, ARC_MAX_BOW)
  const control = [
    start[0] + dx / 2 + (-dy / length) * bow,
    start[1] + dy / 2 + (dx / length) * bow,
  ]

  return {
    path: `M ${pt(start)} Q ${pt(control)} ${pt(end)}`,
    startRef: refOr(control, start, end),
    endRef: refOr(control, end, start),
  }
}

export function getArrowGeometry(
  style: ArrowStyle | undefined,
  start: number[],
  end: number[]
): ArrowGeometry {
  switch (style) {
    case 'curved':
      return curvedGeometry(start, end)
    case 'elbow':
      return elbowGeometry(start, end)
    case 'arc':
      return arcGeometry(start, end)
    default:
      return straightGeometry(start, end)
  }
}
