type ResizeHandlerLifecycle = {
  start?: () => void;
  end?: () => void;
};

export const MIN_RESIZE_WIDTH = 200;
export const MIN_RESIZE_HEIGHT = 200;

// How far the resized element keeps from the right and bottom edges of the
// window.
const WINDOW_MARGIN = 8;

const clamp = (value: number, min: number, max: number) =>
  Math.min(Math.max(value, min), Math.max(min, max));

/**
 * Resizes `target` by a pointer on the grip `el` at its bottom right corner:
 * a mouse, a finger or a pen (CSS `resize` takes no finger, as on an iPad).
 * Its width and height (`style`, as `resizeModal` sets them) follow the
 * pointer, from the minimum of a plugin up to the edges of the window.
 */
export const resizeHandler = (
  el: HTMLElement,
  target: HTMLElement,
  lifecycle?: ResizeHandlerLifecycle,
) => {
  let pointerId: number | null = null;
  let start = {
    width: 0,
    height: 0,
    x: 0,
    y: 0,
    left: 0,
    top: 0,
    extraWidth: 0,
    extraHeight: 0,
  };

  const endResize = () => {
    if (pointerId === null) {
      return;
    }

    pointerId = null;
    lifecycle?.end?.();
  };

  const handlePointerDown = (e: PointerEvent) => {
    if (e.button !== 0) {
      return;
    }

    // The header drags the element: the grip resizes it only.
    e.preventDefault();
    e.stopPropagation();

    const rect = target.getBoundingClientRect();
    const width = parseFloat(target.style.width) || rect.width;
    const height = parseFloat(target.style.height) || rect.height;
    start = {
      width,
      height,
      x: e.clientX,
      y: e.clientY,
      left: rect.left,
      top: rect.top,
      // what it takes beyond its width and height (its padding and border)
      // keeps within the window too
      extraWidth: Math.max(0, rect.width - width),
      extraHeight: Math.max(0, rect.height - height),
    };
    pointerId = e.pointerId;
    lifecycle?.start?.();

    el.setPointerCapture(e.pointerId);
  };

  const handlePointerMove = (e: PointerEvent) => {
    if (e.pointerId !== pointerId) {
      return;
    }

    const width = clamp(
      start.width + e.clientX - start.x,
      MIN_RESIZE_WIDTH,
      window.innerWidth - start.left - start.extraWidth - WINDOW_MARGIN,
    );
    const height = clamp(
      start.height + e.clientY - start.y,
      MIN_RESIZE_HEIGHT,
      window.innerHeight - start.top - start.extraHeight - WINDOW_MARGIN,
    );

    target.style.width = `${width}px`;
    target.style.height = `${height}px`;
  };

  const handlePointerUp = (e: PointerEvent) => {
    if (e.pointerId !== pointerId) {
      return;
    }

    if (el.hasPointerCapture(e.pointerId)) {
      el.releasePointerCapture(e.pointerId);
    }

    endResize();
  };

  const handlePointerEnd = (e: PointerEvent) => {
    if (e.pointerId !== pointerId) {
      return;
    }

    endResize();
  };

  el.addEventListener('pointerdown', handlePointerDown);
  el.addEventListener('pointermove', handlePointerMove);
  el.addEventListener('pointerup', handlePointerUp);
  el.addEventListener('pointercancel', handlePointerEnd);
  el.addEventListener('lostpointercapture', handlePointerEnd);

  return () => {
    el.removeEventListener('pointerdown', handlePointerDown);
    el.removeEventListener('pointermove', handlePointerMove);
    el.removeEventListener('pointerup', handlePointerUp);
    el.removeEventListener('pointercancel', handlePointerEnd);
    el.removeEventListener('lostpointercapture', handlePointerEnd);
    endResize();
  };
};
