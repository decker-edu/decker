import Element from '../core/core.element.js';
import type { BarOptions, Point } from '../types/index.js';
import type { ChartArea } from '../types/geometric.js';
export interface BarProps extends Point {
    base: number;
    horizontal: boolean;
    width: number;
    height: number;
}
export default class BarElement extends Element<BarProps, BarOptions> {
    static id: string;
    static defaults: any;
    static defaultRoutes: any;
    horizontal: boolean;
    base: number;
    width: number;
    height: number;
    inflateAmount: number;
    borderSkipped: {
        top: boolean;
        right: boolean;
        bottom: boolean;
        left: boolean;
    };
    constructor(cfg: any);
    draw(ctx: CanvasRenderingContext2D): void;
    inRange(mouseX: number, mouseY: number, useFinalPosition?: boolean): boolean;
    inXRange(mouseX: number, useFinalPosition?: boolean): boolean;
    inYRange(mouseY: number, useFinalPosition?: boolean): boolean;
    getCenterPoint(useFinalPosition?: boolean): {
        x: number;
        y: number;
    };
    /**
     * The centre of the part of the bar inside the chart area, which the interaction modes
     * measure to and the tooltip points at when the bar is cut off.
     * Returns `null` when no part of the bar is inside, and `undefined` for a subclass that
     * defines its own geometry (it overrides `getCenterPoint`), which keeps the generic rule.
     * @internal
     */
    _getAreaCenter(area: ChartArea, useFinalPosition?: boolean): {
        x: number;
        y: number;
    } | null | undefined;
    getRange(axis: 'x' | 'y'): number;
}
