import type Scale from '../../core/core.scale.js';
import type LineElement from '../../elements/element.line.js';
import type { FillTarget, ComplexFillTarget } from '../../types/index.js';
export type { Scale, LineElement, FillTarget, ComplexFillTarget };
export declare function _resolveTarget(sources: any, index: any, propagate: any): any;
export declare function _decodeFill(line: LineElement, index: number, count: number): any;
export declare function _getTargetPixel(fill: FillTarget | ComplexFillTarget, scale: Scale): number | null;
export declare function _getTargetValue(fill: FillTarget | ComplexFillTarget, scale: Scale, startValue: number): number | undefined;
