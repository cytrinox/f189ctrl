use byteorder::{LittleEndian, ReadBytesExt, WriteBytesExt};
use bytes::Bytes;
use chrono::{DateTime, Local, NaiveTime, Timelike};
use std::{
    io::{self, Cursor},
    str,
};

use super::command::{AcHertz, DbMode, DigitCount, TempUnit};
use crate::rawmea::{RawMeasurement, RawRecordingSession};

/// Device response is build by an ASCII status code
/// and a CARRIGDE RETURN (0x13).
/// For commands returning a data line, the line
/// follows the status response line.
#[derive(Debug, Clone)]
pub enum Response {
    Success(Option<ResponsePayload>), // 0
    SyntaxError,                      // 1
    ExecutionError,                   // 2
    NoData,                           // 5
}

impl PartialEq for Response {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Success(_), Self::Success(_)) => true,
            _ => core::mem::discriminant(self) == core::mem::discriminant(other),
        }
    }
}

#[derive(Debug, Clone)]
pub enum ResponsePayload {
    Id(Ident),
    Settings(DeviceSettings),
    MeasurementBinary(RawMeasurement),
    SavedMeasurements(Vec<RawMeasurement>),
    RecordingSession(RawRecordingSession),
}

#[derive(Debug, Clone)]
pub struct Ident {
    pub model: String,
    pub firmware: String,
    pub serial: String,
}

impl TryFrom<&[u8]> for Ident {
    type Error = io::Error;

    fn try_from(value: &[u8]) -> Result<Self, Self::Error> {
        let value = str::from_utf8(value)
            .map_err(|e| io::Error::new(io::ErrorKind::Other, e))?
            .to_string();
        let values: Vec<&str> = value.split(',').collect();
        if values.len() == 3 {
            Ok(Self {
                model: String::from(values[0]),
                firmware: String::from(values[1]),
                serial: String::from(values[2]),
            })
        } else {
            Err(io::Error::new(
                io::ErrorKind::Other,
                format!("Invalid data for ID response: {}", value),
            ))
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct DeviceSettings {
    // Seconds * 10, range [00:00 - 99:59]
    pub interval: u16,
    // dBm=0 or dBV=1
    pub db_mode: u16,
    // dBm reference in Ohm, [range 1 - 1999]
    pub db_ref: u16,
    /// Offset * 10, but seems to be different for C/F unit?! [range -999.9 - 999.9]
    /// Conversion is wrong in device, the value is always in Fahrenheit, but
    /// the formula used is F=C*9/5, not F=C*9/5+32.
    pub temp_offset: i16,
    // Temp. unit, F=0, C=1
    pub temp_unit: u16,
    // Backlight off, Seconds * 10 [range 00:00 - 99:59]
    pub bl_off: u16,
    /// Internal clock in 1/10 seconds. 0 is 00:00:00, and the counter does
    /// not wrap at midnight: it keeps counting, so it also holds the number of
    /// days since the clock was set. Use [`clock_to_naive_time`] to get the time
    /// of day (`clock % CLOCK_TICKS_PER_DAY`).
    pub clock: u32,
    // Power off, minutes [range 00:00 - 23:59]
    pub po_off: u16,
    // AC Hertz: 50=0, 60=1
    pub hz: u16,
    // Digits (4/5), 4=1, 5=0
    pub digits: u16,
    // Beeper, on=1, off=0
    pub beep: u16,
    // Recoring thd.% * 100, range 0-100
    pub rec_tolerance: u16,
    // Unknown value
    pub unknown1: u8,
    // Always 00 00
    pub unknown2: u16,
}

impl DeviceSettings {
    pub fn beeper(&self) -> bool {
        self.beep == 1
    }
    pub fn set_beeper(&mut self, beep: bool) {
        self.beep = if beep { 1 } else { 0 };
    }

    pub fn digit_count(&self) -> DigitCount {
        match self.digits {
            1 => DigitCount::Digit4,
            0 => DigitCount::Digit5,
            _ => panic!("Unknown digit count: {}", self.digits),
        }
    }

    pub fn set_digit_count(&mut self, digits: DigitCount) {
        match digits {
            DigitCount::Digit4 => self.digits = 1,
            DigitCount::Digit5 => self.digits = 0,
        }
    }

    pub fn ac_hertz(&self) -> AcHertz {
        match self.hz {
            0 => AcHertz::Hertz50,
            1 => AcHertz::Hertz60,
            _ => panic!("Unknown ac hertz: {}", self.hz),
        }
    }

    pub fn set_ac_hertz(&mut self, hertz: AcHertz) {
        match hertz {
            AcHertz::Hertz50 => self.hz = 0,
            AcHertz::Hertz60 => self.hz = 1,
        }
    }

    pub fn backlight_off(&self) -> u16 {
        self.bl_off / 10
    }

    pub fn set_backlight_off(&mut self, seconds: u16) {
        self.bl_off = seconds * 10;
    }

    pub fn autopower_off(&self) -> u16 {
        self.po_off
    }

    pub fn set_autopower_off(&mut self, minutes: u16) {
        self.po_off = minutes;
    }

    pub fn temp_unit(&self) -> TempUnit {
        match self.temp_unit {
            0 => TempUnit::F,
            1 => TempUnit::C,
            _ => panic!("Invalid temp unit"),
        }
    }

    pub fn set_temp_unit(&mut self, unit: TempUnit) {
        self.temp_unit = match unit {
            TempUnit::F => 0,
            TempUnit::C => 1,
        };
    }

    pub fn db_mode(&self) -> DbMode {
        match self.db_mode {
            0 => DbMode::Millivolt,
            1 => DbMode::Volt,
            _ => panic!("Invalid db mode"),
        }
    }

    pub fn set_db_mode(&mut self, mode: DbMode) {
        self.db_mode = match mode {
            DbMode::Millivolt => 0,
            DbMode::Volt => 1,
        };
    }

    pub fn recording_thd(&self) -> u8 {
        (self.rec_tolerance / 100) as u8
    }

    pub fn set_recording_thd(&mut self, thd: u8) {
        self.rec_tolerance = thd as u16 * 100;
    }

    pub fn recording_interval(&self) -> u16 {
        self.interval / 10
    }

    pub fn set_recording_interval(&mut self, seconds: u16) {
        self.interval = seconds * 10;
    }

    pub fn d_bm_ref(&self) -> u16 {
        self.db_ref
    }

    pub fn set_d_bm_ref(&mut self, ohm: u16) {
        self.db_ref = ohm & 0xFFF
    }

    pub fn temp_offset(&self) -> i16 {
        match self.temp_unit {
            0 => self.temp_offset,
            1 => (self.temp_offset as f32 / (9.0 / 5.0)) as i16,
            _ => panic!("Unknown temp_unit"),
        }
    }

    pub fn set_temp_offset(&mut self, offset: i16) {
        if (-1999..=1999).contains(&offset) {
            match self.temp_unit {
                // Fahrenheit
                0 => self.temp_offset = offset,
                // Celsius
                1 => self.temp_offset = ((offset as f32) * (9.0 / 5.0)) as i16,
                _ => panic!("Unknown temp_unit"),
            }
        } else {
            panic!("Temp. offset max allowed = +/-1999, value is: {}", offset);
        }
    }

    pub fn clock(&self) -> NaiveTime {
        clock_to_naive_time(self.clock)
    }

    /// Set the clock to the given time of day, rounded to 1/10 second.
    pub fn set_clock(&mut self, time: NaiveTime) {
        // nanosecond() is >= 1e9 during a leap second.
        let nanos = time.nanosecond().min(999_999_999);
        self.clock = time.num_seconds_from_midnight() * 10 + (nanos + 50_000_000) / 100_000_000;
    }

    /// Encode the settings as the binary payload of the `PS` command.
    ///
    /// The device ends a command line at the first CR (0x0D), even inside this
    /// binary payload. It then rejects the command or, worse, accepts it with
    /// every byte after the CR replaced by 0xFF, which garbles the clock and
    /// resets other settings. The clock is therefore moved to an equivalent
    /// value without a CR byte (see [`wire_safe_clock`]). Any other field
    /// containing a CR byte gives an `InvalidInput` error.
    pub fn as_bytes(&self) -> Result<Bytes, std::io::Error> {
        let clock = wire_safe_clock(self.clock).ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::InvalidInput,
                format!("No CR-free encoding found for clock value {}", self.clock),
            )
        })?;
        let mut cur = Cursor::new(Vec::new());
        cur.write_u16::<LittleEndian>(self.interval)?;
        cur.write_u16::<LittleEndian>(self.db_mode)?;
        cur.write_u16::<LittleEndian>(self.db_ref)?;
        cur.write_i16::<LittleEndian>(self.temp_offset)?;
        cur.write_u16::<LittleEndian>(self.temp_unit)?;
        cur.write_u16::<LittleEndian>(self.bl_off)?;
        cur.write_u32::<LittleEndian>(clock)?;
        cur.write_u16::<LittleEndian>(self.po_off)?;
        cur.write_u16::<LittleEndian>(self.hz)?;
        cur.write_u16::<LittleEndian>(self.digits)?;
        cur.write_u16::<LittleEndian>(self.beep)?;
        cur.write_u16::<LittleEndian>(self.rec_tolerance)?;
        cur.write_u8(self.unknown1)?;
        cur.write_u16::<LittleEndian>(self.unknown2)?;
        let buf = cur.into_inner();
        if let Some(pos) = buf.iter().position(|b| *b == CR) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "Setting '{}' cannot be sent: its encoded value contains the byte 0x0D (CR), \
                     which the device treats as end of command",
                    settings_field_name(pos)
                ),
            ));
        }
        Ok(buf.into())
    }
}

const CR: u8 = b'\r';

/// Field name for a byte offset in the `PS`/`QS` settings payload.
fn settings_field_name(offset: usize) -> &'static str {
    match offset {
        0..=1 => "recording interval",
        2..=3 => "dB mode",
        4..=5 => "dBm reference",
        6..=7 => "temperature offset",
        8..=9 => "temperature unit",
        10..=11 => "backlight off",
        12..=15 => "clock",
        16..=17 => "auto power off",
        18..=19 => "AC frequency",
        20..=21 => "digit count",
        22..=23 => "beeper",
        24..=25 => "recording threshold",
        _ => "unknown",
    }
}

/// Clock ticks (1/10 s) per day.
pub const CLOCK_TICKS_PER_DAY: u32 = 24 * 60 * 60 * 10;

/// Find a clock value close to `clock` whose little-endian encoding contains
/// no CR (0x0D) byte, so it can be sent with the `PS` command.
///
/// Whole days are added or subtracted first: the device counter runs past
/// midnight, so this keeps the time of day exact and changes only bytes 1-3.
/// A CR in byte 0 can only be fixed by moving the clock 1/10 s forward.
pub fn wire_safe_clock(clock: u32) -> Option<u32> {
    let has_cr = |c: u32| c.to_le_bytes().contains(&CR);
    for nudge in [0i64, 1] {
        for days in 0..16i64 {
            for sign in [1i64, -1] {
                let candidate =
                    i64::from(clock) + nudge + sign * days * i64::from(CLOCK_TICKS_PER_DAY);
                if let Ok(c) = u32::try_from(candidate) {
                    if !has_cr(c) {
                        return Some(c);
                    }
                }
            }
        }
    }
    None
}

impl TryFrom<&[u8]> for DeviceSettings {
    type Error = std::io::Error;

    fn try_from(value: &[u8]) -> std::result::Result<Self, Self::Error> {
        if value[0..3].ne(&[b'Q', b'S', b',']) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "Failed to read QS header",
            ));
        }
        let value = &value[3..];
        let mut cur = Cursor::new(value);
        let interval = cur.read_u16::<LittleEndian>()?;
        let db_mode = cur.read_u16::<LittleEndian>()?;
        let db_ref = cur.read_u16::<LittleEndian>()?;
        let temp_offset = cur.read_i16::<LittleEndian>()?;
        let temp_unit = cur.read_u16::<LittleEndian>()?;
        let bl_off = cur.read_u16::<LittleEndian>()?;
        let clock = cur.read_u32::<LittleEndian>()?;
        let po_off = cur.read_u16::<LittleEndian>()?;
        let hz = cur.read_u16::<LittleEndian>()?;
        let digits = cur.read_u16::<LittleEndian>()?;
        let beep = cur.read_u16::<LittleEndian>()?;
        let rec_tolerance = cur.read_u16::<LittleEndian>()?;
        let unknown1 = cur.read_u8()?;
        let unknown2 = cur.read_u16::<LittleEndian>()?;
        Ok(Self {
            interval,
            db_mode,
            db_ref,
            temp_offset,
            temp_unit,
            bl_off,
            clock,
            po_off,
            hz,
            digits,
            beep,
            rec_tolerance,
            unknown1,
            unknown2,
        })
    }
}

/// Time of day for a device clock value.
///
/// Uses integer math: the counter runs for days, and an `f32` loses the
/// 1/10 s resolution after about 19 days (wrong seconds, several seconds off
/// after a year).
pub fn clock_to_naive_time(clock: u32) -> NaiveTime {
    let ticks = clock % CLOCK_TICKS_PER_DAY;
    NaiveTime::from_num_seconds_from_midnight_opt(ticks / 10, (ticks % 10) * 100_000_000)
        .expect("time of day is always below 24h")
}

/// Time between two device clock values. Works across midnight, because the
/// counter does not wrap there. It is negative if the clock was set back
/// between the two readings.
pub fn clock_duration(begin: u32, end: u32) -> chrono::Duration {
    chrono::Duration::milliseconds((i64::from(end) - i64::from(begin)) * 100)
}

/// A device clock value and the host time it was read at, used to give
/// device clock values a full date and time.
///
/// The device clock has no date, but its counter keeps running across
/// days. A value recorded earlier therefore lies `clock_duration(value,
/// anchor.clock)` before `anchor.host`.
///
/// This holds only if the device clock was not set in between. If it was
/// set back, [`ClockAnchor::datetime`] returns `None` for older values. If it
/// was set forward, older values come out too early, which cannot be detected.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ClockAnchor {
    /// Device clock value
    pub clock: u32,
    /// Host time when the device read `clock`
    pub host: DateTime<Local>,
}

impl ClockAnchor {
    pub fn new(clock: u32, host: DateTime<Local>) -> Self {
        Self { clock, host }
    }

    /// Host date and time of a device clock value, or `None` if the value is
    /// later than the anchor (the clock was set back since).
    pub fn datetime(&self, clock: u32) -> Option<DateTime<Local>> {
        if clock > self.clock {
            return None;
        }
        self.host
            .checked_sub_signed(clock_duration(clock, self.clock))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tod(h: u32, m: u32, s: u32, tenths: u32) -> NaiveTime {
        NaiveTime::from_hms_milli_opt(h, m, s, tenths * 100).expect("valid time")
    }

    #[test]
    fn clock_decodes_exactly() {
        // Values read from a Fluke 189 (V2.02).
        assert_eq!(clock_to_naive_time(472227), tod(13, 7, 2, 7));
        assert_eq!(clock_to_naive_time(469886), tod(13, 3, 8, 6));
        // Counter passed midnight on day 1 -> 00:00:03.0
        assert_eq!(clock_to_naive_time(1727999), tod(23, 59, 59, 9));
        assert_eq!(clock_to_naive_time(1728030), tod(0, 0, 3, 0));
        // The f32 version was off by >1 s here (one year after setting).
        assert_eq!(
            clock_to_naive_time(365 * CLOCK_TICKS_PER_DAY + 863999),
            tod(23, 59, 59, 9)
        );
        assert_eq!(clock_to_naive_time(u32::MAX), {
            let t = u32::MAX % CLOCK_TICKS_PER_DAY;
            tod(t / 36000, t / 600 % 60, t / 10 % 60, t % 10)
        });
    }

    #[test]
    fn clock_anchor_dates_older_values() {
        let host = Local::now();
        // Anchor read three days after the clock was set.
        let anchor = ClockAnchor::new(3 * CLOCK_TICKS_PER_DAY + 472227, host);
        assert_eq!(anchor.datetime(anchor.clock), Some(host));
        assert_eq!(
            anchor.datetime(469886),
            Some(host - chrono::Duration::days(3) - chrono::Duration::milliseconds(234100))
        );
        // Clock was set back after this value was recorded.
        assert_eq!(anchor.datetime(anchor.clock + 1), None);
    }

    #[test]
    fn clock_duration_across_midnight() {
        assert_eq!(
            clock_duration(863900, 864100),
            chrono::Duration::seconds(20)
        );
        assert_eq!(
            clock_duration(469699, 470112),
            chrono::Duration::milliseconds(41300)
        );
    }

    #[test]
    fn set_clock_keeps_tenths() {
        let mut s = DeviceSettings::default();
        s.set_clock(NaiveTime::from_hms_milli_opt(13, 7, 2, 740).expect("valid time"));
        assert_eq!(s.clock, 472227);
    }

    #[test]
    fn wire_safe_clock_has_no_cr_and_same_time() {
        // Values that broke `PS` on the device.
        assert_eq!(
            wire_safe_clock(0x000D_2E9C),
            Some(0x000D_2E9C + CLOCK_TICKS_PER_DAY)
        );
        assert_eq!(
            wire_safe_clock(0x0007_0D10),
            Some(0x0007_0D10 + CLOCK_TICKS_PER_DAY)
        );
        assert_eq!(wire_safe_clock(0x0007_200D), Some(0x0007_200E));
        assert_eq!(wire_safe_clock(472227), Some(472227));
        for clock in (0..3 * CLOCK_TICKS_PER_DAY).chain(u32::MAX - CLOCK_TICKS_PER_DAY..=u32::MAX) {
            let safe = wire_safe_clock(clock).expect("CR-free clock");
            assert!(!safe.to_le_bytes().contains(&CR));
            let shift =
                (i64::from(safe) - i64::from(clock)).rem_euclid(i64::from(CLOCK_TICKS_PER_DAY));
            assert!(shift <= 1, "clock {clock} moved by {shift} ticks");
        }
    }

    #[test]
    fn settings_roundtrip_and_cr_check() {
        // QS payload read from a Fluke 189.
        let raw = b"QS,\x70\x17\x00\x00\x58\x02\x00\x00\x01\x00\x00\x00\xa3\x34\x07\x00\x00\x00\x00\x00\x00\x00\x00\x00\x2c\x01\xc0\x00\x00";
        let mut s = DeviceSettings::try_from(&raw[..]).expect("valid QS");
        assert_eq!(s.clock, 472227);
        assert_eq!(s.as_bytes().expect("encodable").as_ref(), &raw[3..]);

        // 23:59:50 contains 0x0D in byte 2 and is sent as the same time on day 1.
        s.clock = 863900;
        let bytes = s.as_bytes().expect("encodable");
        assert!(!bytes.contains(&CR));
        assert_eq!(
            u32::from_le_bytes([bytes[12], bytes[13], bytes[14], bytes[15]]),
            863900 + CLOCK_TICKS_PER_DAY
        );

        // Auto power off of 13 minutes cannot be sent.
        s.set_autopower_off(13);
        let err = s.as_bytes().expect_err("CR in payload");
        assert_eq!(err.kind(), io::ErrorKind::InvalidInput);
        assert!(err.to_string().contains("auto power off"), "{err}");
    }
}
