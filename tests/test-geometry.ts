import { assert, test } from './test';
import { float2, float3 } from '../dist/vector';
import { bezier2, bezier3, bezierClosest, polygon, reduce_spline } from '../dist/geometry';

const cubics = [
	new bezier3(float2(297, 511), float2(234, 511), float2(151, 462), float2(151, 364)),	// quarter arc
	new bezier3(float2(0, 0), float2(100, 100), float2(0, 100), float2(100, 0)),		// crossed handles
	new bezier3(float2(0, 0), float2(50, 80), float2(50, -80), float2(100, 0)),			// two inflections
	new bezier3(float2(-737, 462), float2(-737, 610), float2(-647, 469), float2(-774, 469)),	// loop
	new bezier3(float2(0, 0), float2(10, 0), float2(90, 0), float2(100, 0)),			// straight
];

const samples = (f: (t: number) => float2, n: number) => Array.from({length: n + 1}, (_, i) => f(i / n));
function distance(c: bezier3<float2>, quads: bezier2<float2>[]) {
	const cp = samples(t => c.evaluate(t), 20000);
	return Math.sqrt(Math.max(...quads.flatMap(q => samples(t => q.evaluate(t), 32)).map(p => Math.min(...cp.map(x => x.sub(p).lensq())))));
}

test('bezier3.spline matches evaluate', () => {
	for (const c of cubics) {
		const s = c.spline();
		for (const t of [0, 0.3, 0.8, 1])
			assert(s.c.reduce((a, k, i) => a.add(k.scale(t ** i)), float2(0, 0)).sub(c.evaluate(t)).len() < 1e-9);
	}
});

test('reduce_spline returns a whole spline from c0 to c3', () => {
	for (const c of cubics) {
		const r = reduce_spline(c, 100, 1);
		assert(r.control[0] === c.c0 && r.control[r.control.length - 1] === c.c3 && Number.isInteger(r.length));
	}
});

test('polygon.inside is even-odd and convexInside needs convexity', () => {
	const dart = new polygon([float2(0, 0), float2(4, 0), float2(4, 4), float2(2, 1), float2(0, 4)]);
	assert(dart.inside(float2(1, 1)) && !dart.inside(float2(2, 3)) && !dart.inside(float2(5, 1)));
	const sq = new polygon([float2(0, 0), float2(2, 0), float2(2, 2), float2(0, 2)]);
	assert(sq.convexInside(float2(1, 1)) && !sq.convexInside(float2(3, 1)));
});

test('polygon.inside flattens a planar 3D polygon', () => {
	const sq = new polygon([float3(0, 0, 1), float3(2, 0, 1), float3(2, 2, 1), float3(0, 2, 1)]);
	assert(sq.inside(float3(1, 1, 1)) && !sq.inside(float3(3, 1, 1)) && sq.convexInside(float3(1, 1, 1)));
});

test('bezierClosest finds the nearest point of a quadratic or a cubic', () => {
	for (const c of [new bezier2(float2(0, 0), float2(50, 100), float2(100, 0)), cubics[0], cubics[2]])
		for (const t of [0.1, 0.4, 0.75]) {
			const r = bezierClosest(c.evaluate(t), c);
			assert(r.distSq < 1e-9 && c.evaluate(r.t).sub(c.evaluate(t)).len() < 1e-4);
		}
});
