import { Color } from '../types'

export function isBuiltInColor(color: string | undefined): boolean {
  return Object.values(Color).includes(color as Color)
}

export function isHexColor(color: string | undefined): boolean {
  return !!color && /^#(?:[0-9a-f]{3}){1,2}$/i.test(color)
}

export function getComputedColor(color: string | undefined, type: string): string {
  if (isBuiltInColor(color) || color == null) {
    return `var(--ls-wb-${type}-color-${color ? color : 'default'})`
  }

  if (type === 'background') {
    // Legacy tint, only reached by shapes that predate `fillOpacity`.
    return `color-mix(in srgb, ${color} 15%, var(--ls-primary-background-color))`
  }

  return color
}

/**
 * Fill paint for a shape.
 *
 * Shapes authored before the fill controls existed have no `fillOpacity`, so they
 * keep the old washed-out tint. As soon as the fill is set explicitly the color is
 * used literally — a bright color stays bright instead of being mixed 15% into the
 * canvas background, and built-in names resolve to their vivid value rather than
 * the muted per-theme background variable.
 */
export function getComputedFill(color: string | undefined, fillOpacity?: number): string {
  if (fillOpacity == null) {
    return getComputedColor(color, 'background')
  }

  if (isBuiltInColor(color) || color == null) {
    return `var(--ls-wb-stroke-color-${color ? color : 'default'})`
  }

  return color
}

/** `fillOpacity` is stored as 0-100; SVG wants 0-1. */
export function getComputedFillOpacity(fillOpacity?: number): number {
  if (fillOpacity == null) return 1
  return Math.min(1, Math.max(0, fillOpacity / 100))
}

function hexToRgb(hex: string): [number, number, number] | null {
  const match = /^#([0-9a-f]{3}|[0-9a-f]{6})$/i.exec(hex)
  if (!match) return null

  let digits = match[1]
  if (digits.length === 3) {
    digits = digits
      .split('')
      .map(d => d + d)
      .join('')
  }

  return [
    parseInt(digits.slice(0, 2), 16),
    parseInt(digits.slice(2, 4), 16),
    parseInt(digits.slice(4, 6), 16),
  ]
}

/** WCAG relative luminance, 0 (black) to 1 (white). */
export function getRelativeLuminance(hex: string): number | null {
  const rgb = hexToRgb(hex)
  if (!rgb) return null

  const [r, g, b] = rgb.map(channel => {
    const c = channel / 255
    return c <= 0.03928 ? c / 12.92 : Math.pow((c + 0.055) / 2.055, 2.4)
  })

  return 0.2126 * r + 0.7152 * g + 0.0722 * b
}

/** Black or white, whichever reads better on `background`. */
export function getReadableTextColor(background: string): string {
  const luminance = getRelativeLuminance(background)
  if (luminance == null) return 'var(--ls-wb-text-color-default)'
  return luminance > 0.45 ? '#000000' : '#ffffff'
}

export interface LabelColorProps {
  textColor?: string
  stroke?: string
  fill?: string
  noFill?: boolean
  fillOpacity?: number
}

/**
 * Color for a shape's label.
 *
 * An explicit text color always wins. Otherwise the label used to inherit the
 * stroke color, which reads as invisible whenever the fill is close to it — a
 * black shape with black text. When the shape carries an opaque custom fill we
 * pick black or white against it instead.
 */
export function getComputedLabelColor({
  textColor,
  stroke,
  fill,
  noFill,
  fillOpacity,
}: LabelColorProps): string {
  if (textColor) return getComputedColor(textColor, 'text')

  const opaqueCustomFill =
    !noFill && isHexColor(fill) && fillOpacity != null && fillOpacity >= 60

  if (opaqueCustomFill) return getReadableTextColor(fill as string)

  return getComputedColor(stroke, 'text')
}
