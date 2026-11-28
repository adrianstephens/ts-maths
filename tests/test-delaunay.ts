// delaunay: a valid triangulation (anticlockwise triangles, matching half-edges, tiling exactly the hull, every point used) whose
// circumcircles are empty, on random points, a grid (collinear and cocircular everywhere), a circle, and outlines sampled as a stroke
// finder samples a glyph (long straight runs).
import { assert, test } from './test';
import { delaunay } from '../dist/geometry';

const rnd = (seed: number) => () => (seed = (seed * 16807) % 2147483647) / 2147483647;

function check(name: string, pts: number[]) {
	const	{triangles, halfedges, hull} = delaunay(pts);
	const	n = pts.length / 2, x = (i: number) => pts[2 * i], y = (i: number) => pts[2 * i + 1];
	const	cross = (a: number, b: number, c: number) => (x(b) - x(a)) * (y(c) - y(a)) - (y(b) - y(a)) * (x(c) - x(a));
	let		area = 0;
	for (let t = 0; t < triangles.length; t += 3) {
		const	a = cross(triangles[t], triangles[t + 1], triangles[t + 2]);
		assert(a > 0, `${name}: triangle ${t / 3} not anticlockwise (${a})`);
		area += a / 2;
	}
	for (let h = 0; h < halfedges.length; h++) {
		const	o = halfedges[h];
		if (o >= 0)
			assert(halfedges[o] === h && triangles[o] === triangles[h - h % 3 + (h + 1) % 3], `${name}: half-edge ${h} and ${o} do not match`);
	}
	let		hullArea = 0;
	hull.forEach((p, i) => hullArea += (x(p) * y(hull[(i + 1) % hull.length]) - x(hull[(i + 1) % hull.length]) * y(p)) / 2);
	assert(Math.abs(area - hullArea) <= 1e-9 * Math.abs(hullArea), `${name}: triangles cover ${area}, the hull ${hullArea}`);
	assert(new Set(triangles).size === n, `${name}: ${new Set(triangles).size} of ${n} points used`);
	// across each inner edge, the far point is not inside the circle by more than the grid the points are judged on (which only
	// decides between points that are cocircular on it)
	const	xs = Array.from({length: n}, (_, i) => x(i)), ys = Array.from({length: n}, (_, i) => y(i));
	const	step = Math.max(Math.max(...xs) - Math.min(...xs), Math.max(...ys) - Math.min(...ys)) / (1 << 22);
	let		worst = 0;
	for (let h = 0; h < halfedges.length; h++) {
		const	o = halfedges[h];
		if (o < 0)
			continue;
		const	t = h - h % 3, [a, b, c] = [triangles[t], triangles[t + 1], triangles[t + 2]], p = triangles[o - o % 3 + (o + 2) % 3];
		const	bx = x(b) - x(a), by = y(b) - y(a), cx = x(c) - x(a), cy = y(c) - y(a), d = 2 * (bx * cy - by * cx);
		const	ux = (cy * (bx * bx + by * by) - by * (cx * cx + cy * cy)) / d, uy = (bx * (cx * cx + cy * cy) - cx * (bx * bx + by * by)) / d;
		worst = Math.max(worst, Math.hypot(ux, uy) - Math.hypot(x(p) - x(a) - ux, y(p) - y(a) - uy));
	}
	assert(worst <= 4 * step, `${name}: a point is ${worst / step} grid steps inside a circumcircle`);
	return triangles.length / 3;
}

test('delaunay of random points', () => {
	for (const seed of [1, 2, 3]) {
		const	r = rnd(seed), pts = Array.from({length: 2000}, () => r() * 1000);
		const	t = check(`random ${seed}`, pts);
		assert(t > 1900, `random ${seed}: ${t} triangles`);
	}
});

test('delaunay of a grid', () => {
	const	pts = Array.from({length: 40 * 30}, (_, i) => [i % 40 * 10, Math.floor(i / 40) * 10]).flat();
	assert(check('grid', pts) === 2 * 39 * 29, 'grid: two triangles a cell');
});

test('delaunay of a circle, its centre, and duplicates', () => {
	const	pts = [...Array.from({length: 64}, (_, i) => [Math.cos(i / 32 * Math.PI) * 100, Math.sin(i / 32 * Math.PI) * 100]).flat(), 0, 0];
	assert(check('circle', pts) === 64, 'circle: a fan from the centre');
	const	{triangles} = delaunay([...pts, ...pts.slice(0, 20)]);
	assert(triangles.length / 3 === 64 && Math.max(...triangles) < 65, 'duplicates are left out');
});

test('delaunay of sampled outlines', () => {
	// an L and a ring, sampled every 0.4 units round their edges, as a glyph's outline is for its medial axis
	const	along = (p: number[][]) => p.flatMap(([x0, y0], i) => {
		const	[x1, y1] = p[(i + 1) % p.length], k = Math.ceil(Math.hypot(x1 - x0, y1 - y0) / 0.4);
		return Array.from({length: k}, (_, j) => [x0 + (x1 - x0) * j / k, y0 + (y1 - y0) * j / k]);
	});
	const	ring = (r: number, m = Math.ceil(2 * Math.PI * r / 0.4)) => Array.from({length: m}, (_, i) => [500 + r * Math.cos(i / m * 2 * Math.PI), 300 + r * Math.sin(i / m * 2 * Math.PI)]);
	const	pts = [...along([[0, 0], [300, 0], [300, 80], [80, 80], [80, 700], [0, 700]]), ...ring(150), ...ring(90)].flat();
	check('outlines', pts);
});

test('delaunay of too few or collinear points', () => {
	assert(delaunay([0, 0, 1, 1]).triangles.length === 0, 'two points');
	assert(delaunay([0, 0, 1, 1, 2, 2, 3, 3]).triangles.length === 0, 'collinear');
});
