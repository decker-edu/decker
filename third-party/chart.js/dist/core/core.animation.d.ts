import type { AnyObject } from '../types/basic.js';
export default class Animation {
    /** @internal */
    _active: boolean;
    /** @internal */
    _cancelled: boolean;
    /** @internal */
    _fn: (from: unknown, to: unknown, factor: number) => unknown;
    /** @internal */
    _easing: (t: number) => number;
    /** @internal */
    _start: number;
    /** @internal */
    _duration: number;
    /** @internal */
    _total: number;
    /** @internal */
    _loop: boolean;
    /** @internal */
    _target: AnyObject;
    /** @internal */
    _prop: string;
    /** @internal */
    _from: unknown;
    _to: unknown;
    /** @internal */
    _promises: {
        res: () => void;
        rej: () => void;
    }[];
    constructor(cfg: AnyObject, target: AnyObject, prop: string, to?: unknown, date?: number);
    active(): boolean;
    update(cfg: AnyObject, to: unknown, date: number): void;
    cancel(): void;
    tick(date: number): void;
    wait(): Promise<void>;
    /** @internal */
    _notify(resolved: boolean): void;
}
