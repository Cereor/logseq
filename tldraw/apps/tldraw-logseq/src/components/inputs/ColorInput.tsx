import type { Side } from '@radix-ui/react-popper'
import * as Slider from '@radix-ui/react-slider'
import { Color, isBuiltInColor, isHexColor, debounce, getComputedColor } from '@tldraw/core'
import { TablerIcon } from '../icons'
import { PopoverButton } from '../PopoverButton'
import { Tooltip } from '../Tooltip'
import React from 'react'
import { LogseqContext } from '../../lib/logseq-context'

interface ColorInputProps extends React.HTMLAttributes<HTMLButtonElement> {
  color?: string
  opacity?: number
  popoverSide: Side
  tooltip?: string
  /** Label for the slider; defaults to the shape opacity wording. */
  sliderLabel?: string
  setColor: (value: string) => void
  setOpacity?: (value: number) => void
}

export function ColorInput({
  color,
  opacity,
  popoverSide,
  tooltip,
  sliderLabel,
  setColor,
  setOpacity,
  ...rest
}: ColorInputProps) {
  const {
    handlers: { t },
  } = React.useContext(LogseqContext)

  const customColor = color && !isBuiltInColor(color) ? color : ''
  // Kept separate from `color` so half-typed values like "#f0" survive a keystroke.
  const [hexDraft, setHexDraft] = React.useState(customColor)

  React.useEffect(() => setHexDraft(customColor), [customColor])

  function renderColor(color?: string) {
    return color ? (
      <div className="tl-color-bg" style={{ backgroundColor: getComputedColor(color, 'stroke') }}>
        <div className={`w-full h-full bg-${color}-500`}></div>
      </div>
    ) : (
      <div className={'tl-color-bg'}>
        <TablerIcon name="color-swatch" />
      </div>
    )
  }

  const handleChangeDebounced = React.useMemo(() => {
    let latestValue = ''

    const handler: React.ChangeEventHandler<HTMLInputElement> = e => {
      setColor(latestValue)
    }

    return debounce(handler, 100, e => {
      latestValue = e.target.value
    })
  }, [])

  return (
    <PopoverButton
      {...rest}
      border
      arrow
      side={popoverSide}
      label={
        <Tooltip content={tooltip || t('whiteboard/color')} side={popoverSide} sideOffset={14}>
          {renderColor(color)}
        </Tooltip>
      }
    >
      <div className="p-1">
        <div className={'tl-color-palette'}>
          {[...Object.values(Color).filter(c => c !== ''), ''].map(value => (
            <button
              key={value}
              className={`tl-color-drip m-1${value === color ? ' active' : ''}`}
              onClick={() => setColor(value)}
            >
              {renderColor(value)}
            </button>
          ))}
        </div>

        <div className="flex items-center tl-custom-color">
          <div className={`tl-color-drip m-1 mr-3 ${!isBuiltInColor(color) ? 'active' : ''}`}>
            <div className="color-input-wrapper tl-color-bg" style={{ backgroundColor: isHexColor(customColor) ? customColor : 'transparent' }}>
              <input
                className="color-input cursor-pointer"
                id="tl-custom-color-input"
                type="color"
                value={isHexColor(customColor) ? customColor : '#000000'}
                onChange={handleChangeDebounced}
                style={{ opacity: 0, width: '100%', height: '100%' }}
                {...rest}
              />
            </div>
          </div>
          <input
            type="text"
            className="tl-hex-input"
            value={hexDraft}
            placeholder="#HEX"
            spellCheck={false}
            onChange={e => {
              const value = e.target.value
              setHexDraft(value)
              if (isHexColor(value)) setColor(value)
            }}
            onBlur={() => setHexDraft(customColor)}
            onClick={e => e.stopPropagation()}
            onPointerDown={e => e.stopPropagation()}
            onKeyDown={e => e.stopPropagation()}
          />
          <label htmlFor="tl-custom-color-input" className="cursor-pointer ml-2">
            {t('whiteboard/select-custom-color')}
          </label>
        </div>

        {setOpacity && (
          <div className="mx-1 my-2">
            <div className="tl-slider-label">{sliderLabel || t('whiteboard/opacity')}</div>
            <Slider.Root
              key={color}
              defaultValue={[opacity ?? 0]}
              onValueCommit={value => setOpacity(value[0])}
              max={1}
              step={0.05}
              aria-label={sliderLabel || t('whiteboard/opacity')}
              className="tl-slider-root"
            >
              <Slider.Track className="tl-slider-track">
                <Slider.Range className="tl-slider-range" />
              </Slider.Track>
              <Slider.Thumb className="tl-slider-thumb" />
            </Slider.Root>
          </div>
        )}
      </div>
    </PopoverButton>
  )
}
