import Element from '../core/core.element.js';
import { toFont } from '../helpers/index.js';
import type { AnyObject } from '../types/basic.js';
import type { Chart, ChartArea, ChartEvent, ChartType, FontSpec, LayoutItem, LayoutPosition, LegendItem, LegendOptions } from '../types/index.js';
type PublicLegendOptions = LegendOptions<ChartType>;
type WithResolvedFont<T> = Omit<T, 'font'> & {
    font: Partial<FontSpec>;
};
type LegendCallback<R = void> = (this: Legend, ...args: unknown[]) => R;
/**
 * The legend options as the plugin reads them. They are resolved, so a font is
 * an object and not a scriptable option, and a title may have several lines.
 * The callbacks are only handed to `callback()`, which takes them untyped.
 */
interface LegendOpts extends Omit<PublicLegendOptions, 'labels' | 'title' | 'onClick' | 'onHover' | 'onLeave' | 'textDirection'> {
    labels: WithResolvedFont<Omit<PublicLegendOptions['labels'], 'generateLabels'>> & {
        generateLabels: LegendCallback<LegendItem[]>;
    };
    title: WithResolvedFont<PublicLegendOptions['title']>;
    onClick: LegendCallback;
    onHover: LegendCallback;
    onLeave: LegendCallback;
    textDirection: 'ltr' | 'rtl';
    events?: string[];
}
type LegendFont = ReturnType<typeof toFont>;
/**
 * What every legend item shares: the label font and the symbol, resolved once
 * in `fit()` so that drawing uses what the items were laid out with.
 */
interface LegendLabelLayout {
    font: LegendFont;
    boxWidth: number;
    boxHeight: number;
    /** The height of a one-line item. */
    itemHeight: number;
    /** The symbol is a point style, else a box. */
    usePointStyle: boolean;
    pointStyleWidth: number;
}
/**
 * Where a legend item sits and how large it is. `fit()` stores the size, the
 * row (horizontal legend) or column (vertical legend) and the text width;
 * `adjustHitBoxes()` moves the box to its position on the canvas and stores
 * where the symbol and the text are drawn. Drawing reads only these.
 */
interface LegendHitBox {
    left: number;
    top: number;
    width: number;
    height: number;
    row?: number;
    col?: number;
    /**
     * @private
     */
    _text: {
        /** The width `fit()` measured. */
        width: number;
        /** Where the first line is drawn, after right-to-left mirroring. */
        x: number;
        y: number;
        align: CanvasTextAlign;
    };
    /**
     * The symbol's top left corner, or its center when the labels use point
     * styles, after right-to-left mirroring.
     * @private
     */
    _symbol: {
        x: number;
        y: number;
    };
}
interface LegendColumnSize {
    width: number;
    height: number;
}
export declare class Legend extends Element<AnyObject, LegendOpts> implements LayoutItem {
    _added: boolean;
    legendHitBoxes: LegendHitBox[];
    /**
     * @private
     */
    _hoveredItem: LegendItem | null;
    doughnutMode: boolean;
    chart: Chart;
    ctx: CanvasRenderingContext2D;
    legendItems: LegendItem[];
    columnSizes: LegendColumnSize[];
    lineWidths: number[];
    maxHeight: number;
    maxWidth: number;
    top: number;
    bottom: number;
    left: number;
    right: number;
    height: number;
    width: number;
    _margins: ChartArea;
    position: LayoutPosition;
    weight: number;
    fullSize: boolean;
    /**
     * @private
     */
    _labelLayout: LegendLabelLayout;
    constructor(config: {
        ctx: CanvasRenderingContext2D;
        options: LegendOpts;
        chart: Chart;
    });
    update(maxWidth: number, maxHeight: number, margins: ChartArea): void;
    setDimensions(): void;
    buildLabels(): void;
    fit(): void;
    /**
     * @param maxWidth - the width a row may take, its outer padding included
     * @private
     */
    _fitRows(titleHeight: number, layout: LegendLabelLayout, maxWidth: number): number;
    /**
     * @param maxHeight - the height of the legend, title included, that a column may take with its padding
     * @private
     */
    _fitCols(titleHeight: number, layout: LegendLabelLayout, maxHeight: number): number;
    adjustHitBoxes(): void;
    /**
     * End of a vertical legend column's text area: the next column's left edge
     * minus padding, or the legend's right edge for the last column.
     * @param x - the left edge of the column
     * @param col - the index of the column
     * @private
     */
    _columnRight(x: number, col: number): number;
    isHorizontal(): boolean;
    draw(): void;
    /**
     * @private
     */
    _draw(): void;
    /**
     * @protected
     */
    drawTitle(): void;
    /**
     * @private
     */
    _computeTitleHeight(): number;
    /**
     * @private
     */
    _computeTitleWidth(): number;
    /**
     * @private
     */
    _getLegendItemAt(x: number, y: number): LegendItem | null;
    /**
     * Handle an event
     * @param e - The event to handle
     */
    handleEvent(e: ChartEvent): void;
}
declare const _default: {
    id: string;
    /**
     * For tests
     * @private
     */
    _element: typeof Legend;
    start(chart: any, _args: any, options: any): void;
    stop(chart: any): void;
    beforeUpdate(chart: any, _args: any, options: any): void;
    afterUpdate(chart: any): void;
    afterEvent(chart: any, args: any): void;
    defaults: {
        display: boolean;
        position: string;
        align: string;
        fullSize: boolean;
        reverse: boolean;
        weight: number;
        onClick(_e: any, legendItem: any, legend: any): void;
        onHover: any;
        onLeave: any;
        labels: {
            color: (ctx: any) => any;
            boxWidth: number;
            padding: number;
            generateLabels(chart: any): any;
        };
        title: {
            color: (ctx: any) => any;
            display: boolean;
            position: string;
            text: string;
        };
    };
    descriptors: {
        _scriptable: (name: any) => boolean;
        labels: {
            _scriptable: (name: any) => boolean;
        };
    };
};
export default _default;
