import DatasetController from '../core/core.datasetController.js';
import type { AnyObject } from '../types/basic.js';
import type { ChartMeta, UpdateMode } from '../types/index.js';
import type PointElement from '../elements/element.point.js';
export default class RadarController extends DatasetController {
    static id: string;
    static defaults: any;
    static overrides: any;
    protected getLabelAndValue(index: number): {
        label: string;
        value: string;
    };
    parseObjectData(meta: ChartMeta<'radar'>, data: AnyObject[], start: number, count: number): {
        r: unknown;
    }[];
    update(mode: UpdateMode): void;
    updateElements(points: PointElement[], start: number, count: number, mode: UpdateMode): void;
    draw(): void;
}
