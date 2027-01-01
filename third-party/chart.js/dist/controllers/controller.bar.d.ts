import DatasetController from '../core/core.datasetController.js';
import type { BarParsedData, CartesianScaleOptions, ChartMeta, Scale, UpdateMode } from '../types/index.js';
import type BarElement from '../elements/element.bar.js';
export type BarAxis = 'x' | 'y';
/**
 * A scale as the bar controller reads it, private fields included.
 */
export type BarScale = Scale<CartesianScaleOptions> & {
    axis: BarAxis;
    _cache: {
        $bar?: number[];
    };
    _startPixel: number;
    _endPixel: number;
    _length: number;
};
/**
 * The parsed ends of a floating bar.
 */
export type BarCustom = NonNullable<BarParsedData['_custom']>;
/**
 * One stack of `updateStacks`: the value of each dataset by its index, the last visible
 * dataset with a positive (`_top`) and a negative (`_bottom`) value, and the lengths that
 * `minBarLength` gave the bars.
 */
export interface BarStack {
    [datasetIndex: number]: number;
    _top: number | null;
    _bottom: number | null;
    _visualValues: {
        [datasetIndex: number]: number;
    };
}
export type BarParsed = {
    [axis in BarAxis]?: number;
} & {
    _custom?: BarCustom;
    _stacks?: {
        [axis: string]: BarStack;
    };
};
export type BarMeta = Omit<ChartMeta<'bar', BarElement>, 'stack' | 'iScale' | 'vScale' | '_parsed'> & {
    stack?: string;
    iScale: BarScale;
    vScale: BarScale;
    _parsed: BarParsed[];
};
export interface BarRuler {
    min: number;
    pixels: number[];
    start: number;
    end: number;
    stackCount: number;
    stackIndex: number;
    axisCount: number;
    axisIndex: number;
    scale: BarScale;
    grouped: boolean;
    ratio: number;
}
export default class BarController extends DatasetController {
    static id: string;
    static defaults: any;
    static overrides: any;
    /**
       * Overriding primitive data parsing since we support mixed primitive/array
       * data for float bars
       */
    protected parsePrimitiveData(meta: BarMeta, data: unknown[], start: number, count: number): BarParsed[];
    /**
       * Overriding array data parsing since we support mixed primitive/array
       * data for float bars
       */
    protected parseArrayData(meta: BarMeta, data: unknown[], start: number, count: number): BarParsed[];
    /**
       * Overriding object data parsing since we support mixed primitive/array
       * value-scale data for float bars
       */
    protected parseObjectData(meta: BarMeta, data: unknown[], start: number, count: number): BarParsed[];
    protected updateRangeFromParsed(range: {
        min: number;
        max: number;
    }, scale: BarScale, parsed: BarParsed, stack: unknown): void;
    protected getMaxOverflow(): number | boolean;
    protected getLabelAndValue(index: number): {
        label: string;
        value: string;
    };
    /**
     * A bar hidden by `chart.toggleDataVisibility` collapses to its base.
     */
    protected _isDataVisible(index: number): boolean;
    initialize(): void;
    update(mode: UpdateMode): void;
    updateElements(bars: BarElement[], start: number, count: number, mode: UpdateMode): void;
    /**
       * Returns the stacks based on groups and bar visibility.
       * @param [last] - The dataset index
       * @param [dataIndex] - The data index of the ruler
       * @returns The list of stack IDs
       * @internal
       */
    _getStacks(last?: number, dataIndex?: number): (string | undefined)[];
    /**
       * Returns the effective number of stacks based on groups and bar visibility.
       * @internal
       */
    _getStackCount(index?: number): number;
    /**
     * @internal
     */
    _getAxisCount(): number;
    getFirstScaleIdForIndexAxis(): string;
    /**
     * @internal
     */
    _getAxis(): string[];
    /**
       * Returns the stack index for the given dataset based on groups and bar visibility.
       * @param [datasetIndex] - The dataset index
       * @param [name] - The stack name to find
     * @param [dataIndex]
       * @returns The stack index
       * @internal
       */
    _getStackIndex(datasetIndex?: number, name?: string, dataIndex?: number): number;
    /**
       * @internal
       */
    _getRuler(): BarRuler;
    /**
       * Resolves `base` for one bar. An array or a function gives each bar its own base,
       * resolved with the bar's context. Any other value is shared by all bars and kept
       * until the next `configure()`.
       * @internal
       */
    _resolveBase(index: number): number | undefined;
    /**
       * Note: pixel values are not clamped to the scale area.
       * @internal
       */
    _calculateBarValuePixels(index: number): {
        size: number;
        base: number;
        head: number;
    };
    /**
       * @internal
       */
    _calculateBarIndexPixels(index: number, ruler: BarRuler): {
        base: number;
        head: number;
        center: number;
        size: number;
    };
    draw(): void;
}
