use core::alloc::Layout;

use criterion::{Criterion, criterion_group, criterion_main};
use scheme_rs_gc::{Arena, ObjectHeader};

struct Model {
    layout: Layout,
}

unsafe impl ObjectHeader for Model {
    fn layout(&self) -> Layout {
        self.layout
    }
}

const N: usize = 1000;
const OBJ: Layout = match Layout::from_size_align(64, 16) {
    Ok(layout) => layout,
    Err(_) => panic!(),
};

fn churn(c: &mut Criterion) {
    let mb_64 = 64 << 20;
    let arena = Arena::<Model>::new(mb_64).unwrap();
    c.bench_function("arena: 1000 x 64B alloc, free, sweep", |b| {
        b.iter(|| {
            let mut m = arena.cursor();
            let objs: Vec<_> = (0..N)
                .map(|_| unsafe {
                    let obj = m.alloc(OBJ).unwrap();
                    obj.cast::<Layout>().write(OBJ);
                    obj
                })
                .collect();
            drop(m);
            let mut sweeper = arena.sweeper();
            for obj in objs {
                unsafe { sweeper.free(obj) };
            }
            sweeper.sweep();
        })
    });
    c.bench_function("box: 1000 x 64B alloc, free", |b| {
        b.iter(|| {
            let objs: Vec<Box<[u8; 64]>> = (0..N).map(|_| Box::new([0; 64])).collect();
            drop(objs);
        })
    });
}

criterion_group!(benches, churn);
criterion_main!(benches);
