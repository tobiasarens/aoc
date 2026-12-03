package de.tobiasarens.aoc26.common.structure.grid;

import java.util.List;
import java.util.Map;
import java.util.SortedMap;

public class Grid<T> {

    private SortedMap<Coordinate, T> values;

    public Grid(SortedMap<Coordinate, T> values) {
        this.values = values;
        assert (values.lastKey().x() == values.lastKey().y());
    }

    public List<Coordinate> findAll(T element) {
        return values.entrySet().stream().filter(entry -> entry.getValue().equals(element)).map(Map.Entry::getKey).sorted().toList();
    }

    public List<T> getRow(int row) {
        return values.entrySet().stream().filter(entry -> entry.getKey().y() == row).map(Map.Entry::getValue).toList();
    }

    public List<T> getColumn(int column) {
        return values.entrySet().stream().filter(entry -> entry.getKey().y() == column).map(Map.Entry::getValue).toList();
    }

    public T get(Coordinate coordinate) {
        return values.getOrDefault(coordinate, null);
    }

    public T get(int x, int y) {
        return get(new Coordinate(x, y));
    }

    public int getWidth() {
        return values.lastKey().x();
    }
    public int getHeight() {
        return values.lastKey().y();
    }

}
