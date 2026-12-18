<div align="center">
  <img src="assets/icon_1024.png" alt="MonadAdvance Logo" width="160" />
  <h1>MonadAdvance</h1>
  <p><strong>Full-speed Game Boy Advance emulator in pure Haskell</strong></p>
</div>

---

A full-speed Game Boy Advance (`AGB-001`) emulator written in pure Haskell with perceptual visual, auditory, and sensorimotor optimizations.

## Features

- **CPU, Hardware & Cartridge Support:** 3-stage pipelined ARM7TDMI (ARM + THUMB) core, priority-preempting DMA0–3, cascaded timers, full HLE BIOS decompression, Flash/SRAM/EEPROM saves, live GPIO RTC, and auto-detected Solar, Gyro, and Tilt cartridge sensors.
- **Perceptual Video Pipeline:**
  - **OKLab Cone-Response Color Space:** Precomputed 32,768-entry `O(1)` lookup table transforming GBA `BGR555` reflective LCD colors into perceptually balanced sRGB.
  - **3-Frame Contrast-Masked Gamma 2.0 Temporal Filter:** Goal: looks like GBA, feels like GBA.
- **Perceptual Audio Engine (`48 kHz`):**
  - Hardware-accurate PSG (Channels 1–4) with 8× oversampling, true envelope/sweep timing, and steep 2-pole Direct Sound de-graining.
  - **0.54 ms Cochlear Haas-Effect Precedence & Transient Onset Enhancement:** Sub-millisecond cross-ear spatial fusion with mono-grounded bass and fast/slow envelope onset shaping.
  - **Dynamic Rate Control (DRC):** Locks the GBA's `59.7275 Hz` clock to host `48 kHz` audio output with zero buffer pops or frame stutter.
- **Low-Latency Input:** VBlank-edge (`line 160`) polling with `KeyDown` event latching so fast taps never drop.

## Note

- Has not been playtested widely on commercial ROMs yet at the moment of writing.

## Controls

| GBA Button | Key |
| :--- | :--- |
| **A** | `Z` |
| **B** | `X` |
| **L** | `A` |
| **R** | `S` |
| **Start** | `Enter` |
| **Select** | `Backspace` |
| **D-Pad** | Arrow Keys |
| **Toggle LCD Grid** | `G` |
| **Toggle Menu / Pause** | `Esc` |

### Cartridge Sensors (Auto-Detected)

| Sensor | Supported Titles | Keys |
| :--- | :--- | :--- |
| **Solar Sensor** | *Boktai 1 / 2 / 3* | `[` (Dim Sun) / `]` (Brighten Sun) |
| **Gyroscope** | *WarioWare: Twisted!* | `Q` (Twist Left) / `W` (Twist Right) |
| **Tilt Accelerometer** | *Yoshi Topsy-Turvy* | `I` / `J` / `K` / `L` |

## Build & Run

Requires GHC, `cabal-install`, `SDL2`, and a compatible `llvm` toolchain installed on your system:

```bash
cabal build -O2
cabal run monadadvance -- path/to/rom.gba
```

To build without LLVM using GHC's native code generator instead:

```bash
cabal build -O2 --ghc-options="-fasm"
```

## Usage

Launch **MonadAdvance** directly (double-clicking the executable file or running `cabal run monadadvance`), or pass a `.gba` file on the command line:

```bash
MonadAdvance path/to/rom.gba
```

- **Loading a ROM:** Drag and drop any `.gba` file directly onto the window, or click **OPEN ROM...** in the menu overlay.
- **In-Game Menu (`Esc`):** Press `Esc` at any time while a game is running to pause emulation and toggle the overlay menu, allowing you to swap ROMs or resume play.
- **Saves:** Save data (`.sav`) is automatically loaded from and written next to your `.gba` file.

## Disclaimer

My man, my dude, my babe girl: if you find bugs, send me e-mail. I don't do this GitHub dibbledydoo.
