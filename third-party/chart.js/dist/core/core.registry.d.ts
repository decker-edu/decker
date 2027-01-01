import DatasetController from './core.datasetController.js';
import Element from './core.element.js';
import Scale from './core.scale.js';
import TypedRegistry from './core.typedRegistry.js';
/**
 * Please use the module's default export which provides a singleton instance
 * Note: class is exported for typedoc
 */
export declare class Registry {
    controllers: TypedRegistry;
    elements: TypedRegistry;
    plugins: TypedRegistry;
    scales: TypedRegistry;
    _typedRegistries: TypedRegistry[];
    constructor();
    add(...args: any[]): void;
    remove(...args: any[]): void;
    addControllers(...args: (typeof DatasetController)[]): void;
    addElements(...args: (typeof Element)[]): void;
    addPlugins(...args: any[]): void;
    addScales(...args: (typeof Scale)[]): void;
    getController(id: string): typeof DatasetController;
    getElement(id: string): typeof Element;
    getPlugin(id: string): object;
    getScale(id: string): typeof Scale;
    removeControllers(...args: (typeof DatasetController)[]): void;
    removeElements(...args: (typeof Element)[]): void;
    removePlugins(...args: any[]): void;
    removeScales(...args: (typeof Scale)[]): void;
    /**
     * @internal
     */
    _each(method: 'register' | 'unregister', args: any[], typedRegistry?: TypedRegistry): void;
    /**
     * @internal
     */
    _exec(method: 'register' | 'unregister', registry: TypedRegistry, component: any): void;
    /**
     * @internal
     */
    _getRegistryForType(type: any): TypedRegistry;
    /**
     * @internal
     */
    _get(id: string, typedRegistry: TypedRegistry, type: string): any;
}
declare const _default: Registry;
export default _default;
