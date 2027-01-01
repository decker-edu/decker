import type LineElementClass from '../elements/element.line.js';
import type PointElementClass from '../elements/element.point.js';
export type LineElement = LineElementClass;
export type PointElement = PointElementClass;
export type Segment = {
    start: number;
    end: number;
    loop: boolean;
    style?: any;
};
/**
 * Returns the sub-segment(s) of a line segment that fall in the given bounds
 * @param segment
 * @param segment.start - start index of the segment, referring the points array
 * @param segment.end - end index of the segment, referring the points array
 * @param segment.loop - indicates that the segment is a loop
 * @param [segment.style] - segment style
 * @param points - the points that this segment refers to
 * @param [bounds]
 * @param bounds.property - the property of a `PointElement` we are bounding. `x`, `y` or `angle`.
 * @param bounds.start - start value of the property
 * @param bounds.end - end value of the property
 * @private
 **/
export declare function _boundSegment(segment: {
    start: number;
    end: number;
    loop: boolean;
    style?: object;
}, points: PointElement[], bounds?: {
    property: string;
    start: number;
    end: number;
}): {
    start: number;
    end: number;
    loop: boolean;
    style?: object;
}[];
/**
 * Returns the segments of the line that are inside given bounds
 * @param line
 * @param [bounds]
 * @param bounds.property - the property we are bounding with. `x`, `y` or `angle`.
 * @param bounds.start - start value of the `property`
 * @param bounds.end - end value of the `property`
 * @private
 */
export declare function _boundSegments(line: LineElement, bounds?: {
    property: string;
    start: number;
    end: number;
}): {
    start: number;
    end: number;
    loop: boolean;
    style?: object;
}[];
/**
 * Compute the continuous segments that define the whole line
 * There can be skipped points within a segment, if spanGaps is true.
 * @param line
 * @param [segmentOptions]
 * @private
 */
export declare function _computeSegments(line: LineElement, segmentOptions?: object): Segment[];
