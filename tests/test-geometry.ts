import { assert, test } from './test';
import { float2 } from '../dist/vector';
import { bezier2, bezier3, reduce_spline } from '../dist/geometry';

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
