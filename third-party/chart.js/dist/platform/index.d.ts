import BasePlatform from './platform.base.js';
import BasicPlatform from './platform.basic.js';
import DomPlatform from './platform.dom.js';
export declare function _detectPlatform(canvas: any): typeof BasicPlatform | typeof DomPlatform;
export { BasePlatform, BasicPlatform, DomPlatform };
