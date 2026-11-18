import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import {
  MIN_RESIZE_HEIGHT,
  MIN_RESIZE_WIDTH,
  resizeHandler,
} from './resize-handler.js';

type PointerLikeEvent = MouseEvent & { pointerId: number };

function createPointerEvent(
  type: string,
  init: Partial<PointerEventInit> = {},
): PointerLikeEvent {
  const event = new MouseEvent(type, {
    bubbles: true,
    cancelable: true,
    clientX: init.clientX ?? 0,
    clientY: init.clientY ?? 0,
    button: init.button ?? 0,
  }) as PointerLikeEvent;

  Object.defineProperty(event, 'pointerId', {
    configurable: true,
    value: init.pointerId ?? 1,
  });

  return event;
}

describe('resizeHandler', () => {
  let grip: HTMLElement;
  let target: HTMLElement;

  beforeEach(() => {
    grip = document.createElement('div');
    target = document.createElement('div');
    for (const [name, value] of [
      ['setPointerCapture', vi.fn()],
      ['releasePointerCapture', vi.fn()],
      ['hasPointerCapture', vi.fn().mockReturnValue(true)],
    ] as const) {
      Object.defineProperty(grip, name, { configurable: true, value });
    }
    // laid out as a plugin at 100,50, 300 x 400 with 12 px of padding and
    // border on each side (jsdom lays nothing out)
    target.style.width = '300px';
    target.style.height = '400px';
    target.getBoundingClientRect = () =>
      ({ left: 100, top: 50, width: 324, height: 424 }) as DOMRect;
    target.appendChild(grip);
    document.body.appendChild(target);
    window.innerWidth = 1112;
    window.innerHeight = 834;
  });

  afterEach(() => {
    document.body.innerHTML = '';
    vi.clearAllMocks();
  });

  it('follows the pointer from the grip, a finger as a mouse', () => {
    resizeHandler(grip, target);

    grip.dispatchEvent(
      createPointerEvent('pointerdown', { clientX: 420, clientY: 470 }),
    );
    grip.dispatchEvent(
      createPointerEvent('pointermove', { clientX: 500, clientY: 520 }),
    );

    expect(target.style.width).toBe('380px');
    expect(target.style.height).toBe('450px');
    expect(grip.setPointerCapture).toHaveBeenCalledWith(1);
  });

  it('keeps between the minimum of a plugin and the edges of the window', () => {
    resizeHandler(grip, target);

    grip.dispatchEvent(
      createPointerEvent('pointerdown', { clientX: 420, clientY: 470 }),
    );
    grip.dispatchEvent(
      createPointerEvent('pointermove', { clientX: 0, clientY: 0 }),
    );
    expect(target.style.width).toBe(`${MIN_RESIZE_WIDTH}px`);
    expect(target.style.height).toBe(`${MIN_RESIZE_HEIGHT}px`);

    grip.dispatchEvent(
      createPointerEvent('pointermove', { clientX: 5000, clientY: 5000 }),
    );
    // the window less where it begins, its padding and border, and a margin
    expect(target.style.width).toBe(`${1112 - 100 - 24 - 8}px`);
    expect(target.style.height).toBe(`${834 - 50 - 24 - 8}px`);
  });

  it('ends as the pointer lifts, and takes no other pointer', () => {
    const start = vi.fn();
    const end = vi.fn();
    resizeHandler(grip, target, { start, end });

    grip.dispatchEvent(
      createPointerEvent('pointerdown', { clientX: 420, clientY: 470 }),
    );
    expect(start).toHaveBeenCalledTimes(1);

    grip.dispatchEvent(
      createPointerEvent('pointermove', {
        clientX: 600,
        clientY: 600,
        pointerId: 2,
      }),
    );
    expect(target.style.width).toBe('300px');

    grip.dispatchEvent(
      createPointerEvent('pointerup', { clientX: 420, clientY: 470 }),
    );
    expect(grip.releasePointerCapture).toHaveBeenCalledWith(1);
    expect(end).toHaveBeenCalledTimes(1);

    grip.dispatchEvent(
      createPointerEvent('pointermove', { clientX: 600, clientY: 600 }),
    );
    expect(target.style.width).toBe('300px');
  });

  it('keeps its press from the drag of the header', () => {
    const onParentDown = vi.fn();
    target.addEventListener('pointerdown', onParentDown);
    resizeHandler(grip, target);

    grip.dispatchEvent(createPointerEvent('pointerdown'));

    expect(onParentDown).not.toHaveBeenCalled();
  });

  it('stops listening once disposed', () => {
    const dispose = resizeHandler(grip, target);
    dispose();

    grip.dispatchEvent(
      createPointerEvent('pointerdown', { clientX: 420, clientY: 470 }),
    );
    grip.dispatchEvent(
      createPointerEvent('pointermove', { clientX: 500, clientY: 520 }),
    );

    expect(target.style.width).toBe('300px');
  });
});
