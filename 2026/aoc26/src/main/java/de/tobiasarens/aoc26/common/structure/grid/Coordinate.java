package de.tobiasarens.aoc26.common.structure.grid;

import java.util.Objects;

public record Coordinate (int x, int y) implements Comparable<Coordinate> {

    @Override
    public boolean equals(Object o) {
        if (o == null || getClass() != o.getClass()) return false;
        Coordinate that = (Coordinate) o;
        return x == that.x && y == that.y;
    }

    @Override
    public int hashCode() {
        return Objects.hash(x, y);
    }

    @Override
    public int compareTo(Coordinate o) {
        var cx = Integer.compare(x, o.x());
        return cx != 0 ? cx : Integer.compare(y, o.y());
    }
}
