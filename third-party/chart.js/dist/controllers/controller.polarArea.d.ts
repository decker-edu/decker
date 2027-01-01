import DatasetController from '../core/core.datasetController.js';
import type { AnyObject } from '../types/basic.js';
import type { ChartMeta, UpdateMode } from '../types/index.js';
import type ArcElement from '../elements/element.arc.js';
import type Chart from '../core/core.controller.js';
export default class PolarAreaController extends DatasetController {
    static id: string;
    static defaults: any;
    static overrides: any;
    innerRadius: number;
    outerRadius: number;
    constructor(chart: Chart, datasetIndex: number);
    getLabelAndValue(index: number): {
        label: string;
        value: string;
    };
    /**
     * An arc hidden by `chart.toggleDataVisibility` has no radius.
     * @protected
     */
    protected _isDataVisible(index: number): boolean;
    parseObjectData(meta: ChartMeta<'polarArea'>, data: AnyObject[], start: number, count: number): {
        r: unknown;
    }[];
    update(mode: UpdateMode): void;
    protected getMinMax(): {
        min: number;
        max: number;
    };
    /** @internal */
    _updateRadius(): void;
    updateElements(arcs: ArcElement[], start: number, count: number, mode: UpdateMode): void;
    countVisibleElements(): number;
    /** @internal */
    _computeAngle(index: number, mode: UpdateMode, defaultAngle: number): number;
}
