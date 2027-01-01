import Element from '../core/core.element.js';
import type Chart from '../core/core.controller.js';
import type PointElementClass from './element.point.js';
import type { Segment } from '../helpers/helpers.segment.js';
import type { AnyObject } from '../types/basic.js';
import type { ChartArea, LineOptions, LineProps } from '../types/index.js';
export type PointElement = PointElementClass;
export type PathParams = {
    /** move to starting point (vs line to it) */
    move?: boolean;
    /** path the segment from end to start */
    reverse?: boolean;
    /** limit segment to points starting from `start` index */
    start?: number;
    /** limit segment to points ending at `start` + `count` index */
    end?: number;
};
export default class LineElement<T extends LineProps = LineProps, O extends LineOptions = LineOptions> extends Element<T, O> {
    static id: string;
    static defaults: any;
    static defaultRoutes: any;
    static descriptors: {
        _scriptable: boolean;
        _indexable: (name: string) => boolean;
    };
    /** @internal */
    animated: boolean;
    options: O;
    /** @internal */
    _chart: Chart;
    /** @internal */
    _loop: boolean;
    /** @internal */
    _fullLoop: boolean;
    /** @internal */
    _path: Path2D;
    /** @internal */
    _points: PointElement[];
    /** @internal */
    _segments: Segment[];
    /** @internal */
    _decimated: boolean;
    /** @internal */
    _pointsUpdated: boolean;
    /** @internal */
    _datasetIndex: number;
    constructor(cfg?: AnyObject);
    updateControlPoints(chartArea: ChartArea, indexAxis?: 'x' | 'y' | 'r'): void;
    set points(points: PointElement[]);
    get points(): PointElement[];
    get segments(): Segment[];
    /**
       * First non-skipped point on this line
       */
    first(): PointElement | undefined;
    /**
       * Last non-skipped point on this line
       */
    last(): PointElement | undefined;
    /**
       * Interpolate a point in this line at the same value on `property` as
       * the reference `point` provided
       * @param point - the reference point
       * @param property - the property to match on
       */
    interpolate(point: PointElement, property: string): PointElement | PointElement[] | undefined;
    /**
       * Append a segment of this line to current path.
       * @param ctx
       * @param segment
       * @param segment.start - start index of the segment, referring the points array
       * @param segment.end - end index of the segment, referring the points array
       * @param segment.loop - indicates that the segment is a loop
       * @param [params]
       * @returns true if the segment is a full loop (path should be closed)
       */
    pathSegment(ctx: CanvasRenderingContext2D, segment: {
        start: number;
        end: number;
        loop: boolean;
    }, params?: PathParams): undefined | boolean;
    /**
       * Append all segments of this line to current path.
       * @param ctx
       * @param [start]
       * @param [count]
       * @returns true if line is a full loop (path should be closed)
       */
    path(ctx: CanvasRenderingContext2D | Path2D, start?: number, count?: number): undefined | boolean;
    /**
       * Draw
       * @param ctx
       * @param chartArea
       * @param [start]
       * @param [count]
       */
    draw(ctx: CanvasRenderingContext2D, _chartArea: object, start?: number, count?: number): void;
}
