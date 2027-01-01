export declare const overrides: any;
export declare const descriptors: any;
export type DefaultsRoute = {
    scope: string;
    name: string;
    targetScope: string;
    targetName: string;
};
/**
 * The getter `route` defines, tagged with its route
 */
export type RoutedGetter = (() => any) & {
    route?: DefaultsRoute;
};
/**
 * Please use the module's default export which provides a singleton instance
 * Note: class is exported for typedoc
 */
export declare class Defaults {
    animation: any;
    backgroundColor: string;
    borderColor: string;
    color: string;
    datasets: {};
    devicePixelRatio: (context: any) => any;
    elements: {};
    events: string[];
    font: {
        family: string;
        size: number;
        style: string;
        lineHeight: number;
        weight: any;
    };
    hover: {};
    hoverBackgroundColor: (ctx: any, options: any) => CanvasGradient;
    hoverBorderColor: (ctx: any, options: any) => CanvasGradient;
    hoverColor: (ctx: any, options: any) => CanvasGradient;
    indexAxis: string;
    interaction: {
        mode: string;
        intersect: boolean;
        includeInvisible: boolean;
    };
    maintainAspectRatio: boolean;
    onHover: any;
    onClick: any;
    parsing: boolean;
    plugins: {};
    responsive: boolean;
    scale: any;
    scales: {};
    showLine: boolean;
    drawActiveElementsOnTop: boolean;
    constructor(_descriptors: object, _appliers: Array<(defaults: Defaults) => void>);
    set(scope: string | object, values?: object): any;
    get(scope: string): any;
    describe(scope: string | object, values?: object): any;
    override(scope: string | object, values?: object): any;
    /**
       * Routes the named defaults to fallback to another scope/name.
       * This routing is useful when those target values, like defaults.color, are changed runtime.
       * If the values would be copied, the runtime change would not take effect. By routing, the
       * fallback is evaluated at each access, so its always up to date.
       *
       * Example:
       *
       * 	defaults.route('elements.arc', 'backgroundColor', '', 'color')
       *   - reads the backgroundColor from defaults.color when undefined locally
       *
       * @param scope Scope this route applies to.
       * @param name Property name that should be routed to different namespace when not defined here.
       * @param targetScope The namespace where those properties should be routed to.
       * Empty string ('') is the root of defaults.
       * @param targetName The target name in the target scope the property should be routed to.
       */
    route(scope: string, name: string, targetScope: string, targetName: string): void;
    apply(appliers: Array<(defaults: Defaults) => void>): void;
}
declare const defaults: Defaults;
export default defaults;
/**
 * The routes `route` defined on a scope of the defaults, read from the live
 * scope object, so a scope that was removed or replaced has none. `local`
 * returns the value set for the routed option itself, without its target: the
 * stored value, not a copy.
 * @private
 */
export declare function getRoutes(scope: string): Array<DefaultsRoute & {
    local: () => any;
}>;
