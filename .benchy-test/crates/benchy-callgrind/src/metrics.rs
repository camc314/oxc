use serde::{Deserialize, Serialize};

pub const FORMULA_VERSION: u32 = 1;
pub const REFERENCE_FREQ_GHZ: f64 = 3.0;
pub const L1_MISS_PENALTY: u64 = 5;
pub const LL_MISS_PENALTY: u64 = 35;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SimulationEvents {
    pub ir: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub icycles: Option<u64>,
    #[serde(default)]
    pub i1mr: u64,
    #[serde(default)]
    pub ilmr: u64,
    #[serde(default)]
    pub dr: u64,
    #[serde(default)]
    pub d1mr: u64,
    #[serde(default)]
    pub dlmr: u64,
    #[serde(default)]
    pub dw: u64,
    #[serde(default)]
    pub d1mw: u64,
    #[serde(default)]
    pub dlmw: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sys: Option<u64>,
}

impl SimulationEvents {
    pub fn add_assign(&mut self, other: Self) {
        self.ir = self.ir.saturating_add(other.ir);
        self.icycles = match (self.icycles, other.icycles) {
            (Some(left), Some(right)) => Some(left.saturating_add(right)),
            (Some(left), None) => Some(left),
            (None, Some(right)) => Some(right),
            (None, None) => None,
        };
        self.i1mr = self.i1mr.saturating_add(other.i1mr);
        self.ilmr = self.ilmr.saturating_add(other.ilmr);
        self.dr = self.dr.saturating_add(other.dr);
        self.d1mr = self.d1mr.saturating_add(other.d1mr);
        self.dlmr = self.dlmr.saturating_add(other.dlmr);
        self.dw = self.dw.saturating_add(other.dw);
        self.d1mw = self.d1mw.saturating_add(other.d1mw);
        self.dlmw = self.dlmw.saturating_add(other.dlmw);
        self.sys = match (self.sys, other.sys) {
            (Some(left), Some(right)) => Some(left.saturating_add(right)),
            (Some(left), None) => Some(left),
            (None, Some(right)) => Some(right),
            (None, None) => None,
        };
    }

    #[must_use]
    pub fn scale(self, ratio: f64) -> Self {
        if (ratio - 1.0).abs() < f64::EPSILON {
            return self;
        }
        let clamped = ratio.clamp(0.0, 1.0);
        Self {
            ir: scale_u64(self.ir, clamped),
            icycles: self.icycles.map(|value| scale_u64(value, clamped)),
            i1mr: scale_u64(self.i1mr, clamped),
            ilmr: scale_u64(self.ilmr, clamped),
            dr: scale_u64(self.dr, clamped),
            d1mr: scale_u64(self.d1mr, clamped),
            dlmr: scale_u64(self.dlmr, clamped),
            dw: scale_u64(self.dw, clamped),
            d1mw: scale_u64(self.d1mw, clamped),
            dlmw: scale_u64(self.dlmw, clamped),
            sys: self.sys.map(|value| scale_u64(value, clamped)),
        }
    }

    #[must_use]
    pub fn cycles(self) -> u64 {
        compute_simulation_metrics(self).cycles
    }

    #[must_use]
    pub fn is_zero(self) -> bool {
        self.ir == 0
            && self.icycles.unwrap_or(0) == 0
            && self.i1mr == 0
            && self.ilmr == 0
            && self.dr == 0
            && self.d1mr == 0
            && self.dlmr == 0
            && self.dw == 0
            && self.d1mw == 0
            && self.dlmw == 0
            && self.sys.unwrap_or(0) == 0
    }
}

#[allow(
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    clippy::cast_precision_loss
)]
fn scale_u64(value: u64, ratio: f64) -> u64 {
    ((value as f64) * ratio).round() as u64
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SimulationMetrics {
    pub cycles: u64,
    pub estimated_ns: f64,
    pub ir: u64,
    pub l1_misses: u64,
    pub ll_misses: u64,
    pub formula_version: u32,
}

#[must_use]
pub fn compute_simulation_metrics(events: SimulationEvents) -> SimulationMetrics {
    let base_cycles = events.icycles.unwrap_or(events.ir);
    let l1_misses = events
        .i1mr
        .saturating_add(events.d1mr)
        .saturating_add(events.d1mw);
    let ll_misses = events
        .ilmr
        .saturating_add(events.dlmr)
        .saturating_add(events.dlmw);
    let cycles = base_cycles
        .saturating_add(l1_misses.saturating_mul(L1_MISS_PENALTY))
        .saturating_add(ll_misses.saturating_mul(LL_MISS_PENALTY))
        .saturating_add(events.sys.unwrap_or(0));

    #[allow(clippy::cast_precision_loss)]
    let estimated_ns = (cycles as f64) / REFERENCE_FREQ_GHZ;

    SimulationMetrics {
        cycles,
        estimated_ns,
        ir: events.ir,
        l1_misses,
        ll_misses,
        formula_version: FORMULA_VERSION,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EventKind {
    Ir,
    Icycles,
    I1mr,
    Ilmr,
    Dr,
    D1mr,
    Dlmr,
    Dw,
    D1mw,
    Dlmw,
    Sys,
    Unknown,
}

#[derive(Debug, Clone, Default)]
pub struct EventColumnMap {
    columns: Vec<EventKind>,
}

impl EventColumnMap {
    #[must_use]
    pub fn from_header(events_header: &str) -> Self {
        let columns = events_header
            .split_whitespace()
            .map(|token| match token {
                "Ir" => EventKind::Ir,
                "Icycles" | "CEst" => EventKind::Icycles,
                "I1mr" => EventKind::I1mr,
                "ILmr" | "Ilmr" | "I2mr" => EventKind::Ilmr,
                "Dr" => EventKind::Dr,
                "D1mr" => EventKind::D1mr,
                "DLmr" | "Dlmr" | "D2mr" => EventKind::Dlmr,
                "Dw" => EventKind::Dw,
                "D1mw" => EventKind::D1mw,
                "DLmw" | "Dlmw" | "D2mw" => EventKind::Dlmw,
                "sysTime" | "sysCpuTime" | "Sys" => EventKind::Sys,
                _ => EventKind::Unknown,
            })
            .collect();
        Self { columns }
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty()
    }

    #[must_use]
    pub fn parse_values(&self, tokens: &[&str]) -> SimulationEvents {
        let mut events = SimulationEvents::default();
        for (index, token) in tokens.iter().enumerate() {
            let Some(kind) = self.columns.get(index) else {
                break;
            };
            let Ok(value) = token.parse::<u64>() else {
                continue;
            };
            match kind {
                EventKind::Ir => events.ir = events.ir.saturating_add(value),
                EventKind::Icycles => {
                    events.icycles = Some(events.icycles.unwrap_or(0).saturating_add(value));
                }
                EventKind::I1mr => events.i1mr = events.i1mr.saturating_add(value),
                EventKind::Ilmr => events.ilmr = events.ilmr.saturating_add(value),
                EventKind::Dr => events.dr = events.dr.saturating_add(value),
                EventKind::D1mr => events.d1mr = events.d1mr.saturating_add(value),
                EventKind::Dlmr => events.dlmr = events.dlmr.saturating_add(value),
                EventKind::Dw => events.dw = events.dw.saturating_add(value),
                EventKind::D1mw => events.d1mw = events.d1mw.saturating_add(value),
                EventKind::Dlmw => events.dlmw = events.dlmw.saturating_add(value),
                EventKind::Sys => {
                    events.sys = Some(events.sys.unwrap_or(0).saturating_add(value));
                }
                EventKind::Unknown => {}
            }
        }
        events
    }
}
