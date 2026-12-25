import type { Decoration } from '@tldraw/core'
import { intersectCircleLineSegment } from '@tldraw/intersect'
import Vec from '@tldraw/vec'
import { getArrowGeometry, type ArrowStyle } from './arrowPaths'

export function getArrowArcPath(start: number[], end: number[], circle: number[], bend: number) {
  return [
    'M',
    start[0],
    start[1],
    'A',
    circle[2],
    circle[2],
    0,
    0,
    bend < 0 ? 0 : 1,
    end[0],
    end[1],
  ].join(' ')
}

export function getStraightArrowHeadPoints(A: number[], B: number[], r: number) {
  const ints = intersectCircleLineSegment(A, r, A, B).points
  if (!ints) {
    console.warn('Could not find an intersection for the arrow head.')
    return { left: A, right: A }
  }
  const int = ints[0]
  const left = int ? Vec.rotWith(int, A, Math.PI / 6) : A
  const right = int ? Vec.rotWith(int, A, -Math.PI / 6) : A
  return { left, right }
}

export function getStraightArrowHeadPath(A: number[], B: number[], r: number) {
  const { left, right } = getStraightArrowHeadPoints(A, B, r)
  return `M ${left} L ${A} ${right}`
}

/**
 * The outline used for the selection indicator. It has to trace the same route
 * the arrow draws, or the indicator floats away from a curved connector.
 */
export function getArrowPath(
  style: {
    strokeWidth: number
  },
  start: number[],
  end: number[],
  decorationStart: Decoration | undefined,
  decorationEnd: Decoration | undefined,
  arrowStyle?: ArrowStyle
) {
  const strokeWidth = style.strokeWidth
  const arrowDist = Vec.dist(start, end)
  const arrowHeadLength = Math.min(arrowDist / 3, strokeWidth * 16)
  const geometry = getArrowGeometry(arrowStyle, start, end)
  const path: (string | number)[] = [geometry.path]
  if (decorationStart) {
    path.push(getStraightArrowHeadPath(start, geometry.startRef, arrowHeadLength))
  }
  if (decorationEnd) {
    path.push(getStraightArrowHeadPath(end, geometry.endRef, arrowHeadLength))
  }
  return path.join(' ')
}
