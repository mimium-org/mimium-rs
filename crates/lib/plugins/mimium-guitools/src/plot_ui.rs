use egui::Color32;
use egui_plot::{Line, LineStyle, PlotPoints};
use ringbuf::{
    HeapCons, HeapRb,
    traits::{Consumer, Observer},
};
pub(crate) struct PlotUi {
    label: String,
    color: Color32,
    buf: HeapCons<f64>,
    /// Buffers of programs that may be swapped in. The first one that gets data becomes `buf`.
    next_bufs: Vec<HeapCons<f64>>,
    local_buf: Vec<f64>,
    update_index: usize,
    /// Whether this plot has ever received any data from a producer.
    has_data: bool,
}
impl PlotUi {
    /// Take the values that were sent and not drawn yet.
    #[cfg(test)]
    pub(crate) fn take_received(&mut self) -> Vec<f64> {
        std::iter::from_fn(|| self.try_pop()).collect()
    }

    pub(crate) fn label(&self) -> &str {
        &self.label
    }

    #[cfg(test)]
    pub(crate) fn next_buf_count(&self) -> usize {
        self.next_bufs.len()
    }

    /// Continue with values from another buffer as soon as that gets any.
    pub(crate) fn add_next_buf(&mut self, buf: HeapCons<f64>) {
        // Drop the buffers of programs that are gone and never sent anything.
        self.next_bufs
            .retain(|buf| buf.write_is_held() || !buf.is_empty());
        self.next_bufs.push(buf);
    }

    fn try_pop(&mut self) -> Option<f64> {
        self.buf.try_pop().or_else(|| {
            let next = self.next_bufs.iter().position(|buf| !buf.is_empty())?;
            // Older buffers belong to programs that were replaced before they sent anything.
            self.buf = self.next_bufs.drain(..=next).next_back()?;
            self.buf.try_pop()
        })
    }

    pub fn new(label: &str, buf: HeapCons<f64>, color: Color32) -> Self {
        let local_buf = (0..4096).map(|_| 0.0).collect();

        Self {
            label: label.to_string(),
            color,
            buf,
            next_bufs: Vec::new(),
            local_buf,
            update_index: 0,
            has_data: false,
        }
    }
    pub fn new_test(label: &str) -> Self {
        let local_buf = (0..4096)
            .map(|t| (std::f64::consts::PI * 2.0 * (t as f64 / 4096.0)).sin())
            .collect();
        Self {
            label: label.to_string(),
            color: Color32::from_rgb(255, 0, 0),
            buf: HeapCons::new(HeapRb::new(10).into()),
            next_bufs: Vec::new(),
            local_buf,
            update_index: 0,
            has_data: true, // test data is pre-filled
        }
    }
    /// Returns true if this plot has received data at least once.
    pub(crate) fn has_data(&self) -> bool {
        self.has_data
    }

    pub(crate) fn draw_line(&mut self) -> (bool, Line) {
        let mut request_repaint = false;
        while let Some(s) = self.try_pop() {
            request_repaint = true;
            self.has_data = true;
            self.local_buf[self.update_index] = s;
            self.update_index = (self.update_index + 1) % self.local_buf.len();
        }

        let line = Line::new(PlotPoints::from_parametric_callback(
            |t| (t, self.local_buf[t as usize]),
            0.0..4096.0,
            4096,
        ))
        // .color(...)
        .color(self.color)
        .style(LineStyle::Solid)
        .name(&self.label);
        (request_repaint, line)
    }
}
