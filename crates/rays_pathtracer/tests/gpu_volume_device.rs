use crate::common::{self, meshes, pt};
use ogpu_core::backend as ogpu;
use ogpu_core::types::{BufferDescriptor, BufferUsage, Memory};
use rays::{scene3, volume};
use rays_math::vec3;
use rays_pathtracer::{rays_pathtracer as p, volume::scene_volume};
use std::cell::RefCell;
use std::sync::{Arc, atomic::{AtomicUsize, Ordering}};

thread_local! {
    static GRIDS: RefCell<Option<(ogpu::Buffer, ogpu::Buffer)>> = const { RefCell::new(None) };
}

struct Resident {
    density: Arc<Vec<f64>>,
    temperature: Arc<Vec<f64>>,
    reads: Arc<AtomicUsize>,
}

impl volume::DeviceVolume for Resident {
    fn has_temperature(&self) -> bool { true }

    fn read(&self) -> Result<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>), String> {
        self.reads.fetch_add(1, Ordering::Relaxed);
        Ok((self.density.clone(), Some(self.temperature.clone())))
    }

    fn buffers(&self) -> Option<Box<dyn std::any::Any>> {
        GRIDS.with_borrow(|grids| grids.as_ref().map(|(d, t)| {
            Box::new((d.clone(), Some(t.clone()))) as Box<dyn std::any::Any>
        }))
    }
}

fn medium(volume: volume::Volume, scale: f64, cubic: bool, prefilter: bool) -> p::SceneVolume {
    let light = volume::emission(vec3::create(0.9, 0.4, 0.2), 1.5, 0.25).unwrap();
    let mut look = volume::smoke(0.4, 0.3, 0.).unwrap();
    look.emission = light;
    look.density_scale = scale;
    look.look.density_floor = 0.125;
    look.look.cubic_density = cubic;
    look.look.prefilter_density = prefilter;
    let scene = scene3::create(None, None, None, None, vec![scene3::volume(Some(look), volume)]).unwrap();
    scene_volume(&scene).unwrap().unwrap()
}

fn resident_volume_matches_host() {
    if !common::gpu() { return; }
    let lease = common::lease();
    let gpu = renderer::renderer::gpu_device(&lease);
    let extent = [17, 9, 1];
    let origin = vec3::create(-1., -1., -1.);
    let size = vec3::create(2., 2., 2.);
    let density = Arc::new((0..153).map(|i| if i % 17 == 8 { 1.25 } else { (i % 7) as f64 / 8. }).collect::<Vec<_>>());
    let temperature = Arc::new((0..153).map(|i| (i / 17) as f64 / 4.).collect::<Vec<_>>());
    let upload = |samples: &[f64]| {
        let bytes: Vec<u8> = samples.iter().flat_map(|&v| (v as f32).to_le_bytes()).collect();
        let buffer = ogpu::create_buffer(&gpu, BufferDescriptor {
            label: Some("resident path tracer test grid".into()),
            size: bytes.len() as i64,
            usage: vec![BufferUsage::Storage],
        }, Some(Memory::Shared)).unwrap();
        ogpu::write_buffer(&buffer, 0, &bytes).unwrap();
        buffer
    };
    let grids = (upload(&density), upload(&temperature));
    GRIDS.replace(Some(grids.clone()));
    let reads = Arc::new(AtomicUsize::new(0));
    let resident = volume::create_device(extent, origin, size, Arc::new(Resident {
        density: density.clone(), temperature: temperature.clone(), reads: reads.clone(),
    })).unwrap();
    let host = volume::create(extent, origin, size, density, Some(temperature)).unwrap();
    let camera = rays::camera::perspective(None, None, None, vec3::create(0., 0., 4.), vec3::zero()).unwrap();
    let scene = p::Scene {
        objects: vec![(meshes::box_mesh(vec3::create(0., -10., 0.), vec3::create(1., 1., 1.)), pt::material(pt::rgb(0., 0., 0.)))],
        spheres: vec![], strands: vec![], lights: vec![],
        environment: p::Environment { sky: pt::rgb(0., 0., 0.), ground: pt::rgb(0., 0., 0.), panels: vec![] },
    };
    let options = p::CreateOptions { spp: Some(4), bounces: Some(1), ..Default::default() };
    let mut tracer = pt::get(p::create(&options, 32, 24, &scene));
    let results = (|| {
        let mut render = |volume| {
            p::set_scene_volume(&mut tracer, Some(&volume))?;
            p::reset(&mut tracer);
            p::render(&mut tracer, &camera)?;
            p::flush(&mut tracer)?;
            Ok::<_, String>(pt::pixels(&tracer))
        };
        let mut comparisons = Vec::new();
        let mut cubic_without_prefilter = None;
        for (scale, cubic, prefilter) in [(1., false, false), (0.5, true, false), (0.5, true, true)] {
            let device = render(medium(resident.clone(), scale, cubic, prefilter))?;
            let reference = render(medium(host.clone(), scale, cubic, prefilter))?;
            let worst = device.iter().zip(reference).map(|(a, b)| a.abs_diff(b)).max().unwrap_or(255);
            let glowing = device.chunks_exact(4).filter(|pixel| pixel[0] > 30).count();
            comparisons.push((worst, glowing));
            if prefilter {
                assert_ne!(Some(&device), cubic_without_prefilter.as_ref());
            } else if cubic {
                cubic_without_prefilter = Some(device);
            }
        }
        Ok::<_, String>(comparisons)
    })();
    p::destroy(&mut tracer);
    GRIDS.take();
    ogpu::destroy_buffer(&grids.0).unwrap();
    ogpu::destroy_buffer(&grids.1).unwrap();
    assert_eq!(reads.load(Ordering::Relaxed), 0);
    for (worst, glowing) in pt::get(results) {
        println!("resident path tracer volume: max channel difference {worst}/255, {glowing} glowing pixels");
        assert!(worst <= 3);
        assert!(glowing > 100);
    }
}

pub const CASES: &[(&str, fn())] = &[("resident_volume_matches_host", resident_volume_matches_host)];
