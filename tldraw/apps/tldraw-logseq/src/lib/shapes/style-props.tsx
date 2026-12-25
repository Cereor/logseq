export interface CustomStyleProps {
  noFill: boolean
  fill: string
  stroke: string
  strokeWidth: number
  strokeType: 'dashed' | 'line'
  opacity: number
  /**
   * 0-100. Left undefined for shapes authored before the fill controls existed, which
   * keeps them on the old tinted rendering — see `getComputedFill`.
   */
  fillOpacity?: number
}

export function withClampedStyles<P>(_self: unknown, props: P & Partial<CustomStyleProps>) {
  if (props.strokeWidth !== undefined) props.strokeWidth = Math.max(props.strokeWidth, 1)
  if (props.opacity !== undefined) props.opacity = Math.min(1, Math.max(props.opacity, 0))
  if (props.fillOpacity !== undefined) {
    props.fillOpacity = Math.round(Math.min(100, Math.max(props.fillOpacity, 0)))
  }

  return props
}
