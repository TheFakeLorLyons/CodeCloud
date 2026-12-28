"""The tower: bands that narrow toward the lamp, and the beam that turns."""
from shapes import cone_of_light, drum, painted, turning

RED, WHITE, GOLD, SLATE = (0.6, 0.04, 0.03), (0.85, 0.82, 0.75), (1.0, 0.62, 0.18), (0.08, 0.09, 0.11)


def tower(bottom, bands=6, base=1.3, taper=0.1, band_height=0.8):
    for index in range(bands):
        band = drum(f"band {index}", base - taper * index, base - taper * (index + 1), band_height,
                    bottom + index * band_height)
        painted(band, RED if index % 2 else WHITE)
    top = bottom + bands * band_height
    painted(drum("balcony", 0.95, 0.95, 0.12, top), SLATE)
    painted(drum("lamp", 0.42, 0.42, 0.6, top + 0.12), GOLD, glow=6.0)
    painted(drum("roof", 0.7, 0.02, 0.6, top + 0.72), RED)
    turning(cone_of_light("beam", 18.0, 1.9, top + 0.42, GOLD), turns=2)
