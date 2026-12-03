package de.tobiasarens.aoc26.day03;

import de.tobiasarens.aoc26.common.structure.grid.Coordinate;
import de.tobiasarens.aoc26.common.structure.grid.Grid;

import java.util.SortedMap;
import java.util.TreeMap;

import static de.tobiasarens.aoc26.day03.Element.NONE;
import static de.tobiasarens.aoc26.day03.Element.TREE;

public class Forest extends Grid<Element> {

    public Forest(SortedMap<Coordinate, Element> values) {
        super(values);
    }

    public static Forest fromString(String input) {
        SortedMap<Coordinate, Element> values = new TreeMap();

        int x = 0;
        int y = 0;

        for(var line: input.split("\n")) {
            for(var c: line.toCharArray()) {
                Element elem = c == '#' ? TREE: NONE;
                values.put(new Coordinate(x, y), elem);
                x++;
            }
            x = 0;
            y++;
        }

        return new Forest(values);
    }



}
