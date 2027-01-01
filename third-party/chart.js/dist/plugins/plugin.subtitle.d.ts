import type Chart from '../core/core.controller.js';
import type { EmptyObject } from '../types/basic.js';
import type { TitleOptions } from '../types/index.js';
declare const _default: {
    id: string;
    start(chart: Chart, _args: EmptyObject, options: TitleOptions): void;
    stop(chart: Chart): void;
    beforeUpdate(chart: Chart, _args: any, options: TitleOptions): void;
    defaults: {
        align: string;
        display: boolean;
        font: {
            weight: string;
        };
        fullSize: boolean;
        padding: number;
        position: string;
        text: string;
        weight: number;
    };
    defaultRoutes: {
        color: string;
    };
    descriptors: {
        _scriptable: boolean;
        _indexable: boolean;
    };
};
export default _default;
