import { TextUtils } from '@tldraw/core'
import * as React from 'react'
import { getTextLabelSize } from '@tldraw/core'
import { TextAreaUtils } from './TextAreaUtils'

const stopPropagation = (e: KeyboardEvent | React.SyntheticEvent<any, Event>) => e.stopPropagation()

const placeholder = "Enter text"
export interface TextLabelProps {
  font: string
  text: string
  color: string
  fontStyle: string
  fontSize: number
  fontWeight: number
  onBlur?: () => void
  onChange: (text: string) => void
  offsetY?: number
  offsetX?: number
  scale?: number
  isEditing?: boolean
  pointerEvents?: boolean
  width?: number
  height?: number
  textAlign?: 'left' | 'center' | 'right'
}

export const TextLabel = React.memo(function TextLabel({
  font,
  text,
  color,
  fontStyle,
  fontSize,
  fontWeight,
  offsetX = 0,
  offsetY = 0,
  scale = 1,
  isEditing = false,
  pointerEvents = false,
  width,
  height,
  textAlign = 'center',
  onBlur,
  onChange,
}: TextLabelProps) {
  const rInput = React.useRef<HTMLDivElement>(null)
  const rIsMounted = React.useRef(false)
  const initialText = React.useRef(text || placeholder)

  const handleChange = React.useCallback(
    (e: React.FormEvent<HTMLDivElement>) => {
      onChange(e.currentTarget.innerHTML)
    },
    [onChange]
  )
  const handleKeyDown = React.useCallback(
    (e: React.KeyboardEvent<HTMLDivElement>) => {
      if (e.key === 'Escape') return

      if (e.key === 'Tab' && text.length === 0) {
        e.preventDefault()
        return
      }

      if (!(e.key === 'Meta' || e.metaKey)) {
        e.stopPropagation()
      } else if (e.key === 'b' && e.metaKey) {
        document.execCommand('bold', false)
        e.stopPropagation()
        e.preventDefault()
        handleChange(e as any)
        return
      } else if (e.key === 'i' && e.metaKey) {
        document.execCommand('italic', false)
        e.stopPropagation()
        e.preventDefault()
        handleChange(e as any)
        return
      } else if (e.key === 'z' && e.metaKey) {
        document.execCommand(e.shiftKey ? 'redo' : 'undo', false)
        e.stopPropagation()
        e.preventDefault()
        handleChange(e as any)
        return
      }

      if (e.key === 'Tab') {
        e.preventDefault()
        // Indent disabled for contentEditable for simplicity right now
      }
    },
    [onChange, text, handleChange]
  )

  const handleBlur = React.useCallback(
    (e: React.FocusEvent<HTMLDivElement>) => {
      if (!isEditing) return
      onBlur?.()
    },
    [onBlur, isEditing]
  )

  const handleFocus = React.useCallback(
    (e: React.FocusEvent<HTMLDivElement>) => {
      if (!isEditing || !rIsMounted.current) return
    },
    [isEditing]
  )

  const handlePointerDown = React.useCallback(
    e => {
      if (isEditing) {
        e.stopPropagation()
      }
    },
    [isEditing]
  )

  React.useEffect(() => {
    if (isEditing) {
      requestAnimationFrame(() => {
        rIsMounted.current = true
        const elm = rInput.current
        if (elm) {
          elm.focus()
          // Select all content if it was the placeholder
          if (elm.innerHTML === placeholder) {
             document.execCommand('selectAll', false, null)
          }
        }
      })
    } else {
       initialText.current = text || placeholder
    }
  }, [isEditing, onBlur, text])

  const rInnerWrapper = React.useRef<HTMLDivElement>(null)

  React.useLayoutEffect(() => {
    const elm = rInnerWrapper.current
    if (!elm) return
    elm.style.transform = `scale(${scale}, ${scale}) translate(${offsetX}px, ${offsetY}px)`
    if (width) {
      elm.style.width = width + 'px'
      elm.style.whiteSpace = 'pre-wrap'
      elm.style.wordBreak = 'break-word'
    } else {
      const size = getTextLabelSize(
        text || placeholder,
        { fontFamily: 'var(--ls-font-family)', fontSize, lineHeight: 1, fontWeight },
        4
      )
      elm.style.width = size[0] + 1 + 'px'
      elm.style.height = size[1] + 1 + 'px'
    }
    if (height) {
      elm.style.height = height + 'px'
      elm.style.display = 'flex'
      elm.style.alignItems = 'center'
      elm.style.justifyContent = textAlign === 'center' ? 'center' : textAlign === 'right' ? 'flex-end' : 'flex-start'
    }
  }, [text, fontWeight, fontSize, offsetY, offsetX, scale, width, height, textAlign])

  return (
    <div className="tl-text-label-wrapper">
      <div
        className="tl-text-label-inner-wrapper"
        ref={rInnerWrapper}
        style={{
          font,
          fontStyle,
          fontSize,
          fontWeight,
          color,
          pointerEvents: pointerEvents ? 'all' : 'none',
          userSelect: isEditing ? 'text' : 'none',
        }}
      >
        <style>{`.tl-text-label-inner-wrapper * { color: inherit !important; }`}</style>
        {isEditing ? (
          <div
            ref={rInput}
            contentEditable
            suppressContentEditableWarning
            style={{
              font,
              color,
              fontStyle,
              fontSize,
              fontWeight,
              width: '100%',
              textAlign,
              outline: 'none',
              cursor: 'text',
              minHeight: '1em'
            }}
            className="tl-text-label-contenteditable"
            onInput={handleChange}
            onKeyDown={handleKeyDown}
            onBlur={handleBlur}
            onPointerDown={handlePointerDown}
            onContextMenu={stopPropagation}
            onCopy={stopPropagation}
            onPaste={stopPropagation}
            onCut={stopPropagation}
            dangerouslySetInnerHTML={{ __html: initialText.current }}
          />
        ) : (
          <div style={{ width: '100%', textAlign }} dangerouslySetInnerHTML={{ __html: text }} />
        )}
      </div>
    </div>
  )
})
