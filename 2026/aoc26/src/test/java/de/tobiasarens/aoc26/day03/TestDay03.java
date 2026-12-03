package de.tobiasarens.aoc26.day03;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

public class TestDay03 {

    private Day03Service service = new Day03Service();

    public void testPart1(String input, int expectedResult) {
        var result = service.part1(input);
        Assertions.assertEquals(expectedResult, result.result());
    }

    @Test
    public void testPart1Examples1() {
        String ex = "#...#\n" +
                ".....\n" +
                ".....\n" +
                ".....\n" +
                "#...#\n";
        testPart1(ex, 1);

        ex = ".#..#\n" +
                ".....\n" +
                ".....\n" +
                ".#..#\n" +
                ".....\n";
        testPart1(ex, 1);

        ex = ".....\n" +
                ".....\n" +
                ".##..\n" +
                ".##..\n" +
                ".....\n";
        testPart1(ex, 1);
        ex = "#.###\n" +
                ".##.#\n" +
                "##.##\n" +
                ".#.#.\n" +
                ".##.#\n";
        testPart1(ex, 1);
    }

    @Test
    public void testPart1Examples2() {
        String ex = "#..#\n" +
                ".##.\n" +
                ".##.\n" +
                "#..#\n";
        testPart1(ex, 2);

        ex = "#...#\n" +
                ".....\n" +
                "..#.#\n" +
                ".....\n" +
                "#.#.#\n";
        testPart1(ex, 2);

        ex = "#...#..\n" +
                ".......\n" +
                "..#...#\n" +
                ".......\n" +
                "#...#..\n" +
                ".......\n" +
                "..#...#\n";
        testPart1(ex, 2);

        ex = ".##..\n" +
                ".##.#\n" +
                ".....\n" +
                "#.##.\n" +
                "..##.\n";
        testPart1(ex, 2);
    }

    @Test
    public void testPart1ExamplesOther() {
        String ex = "#.#.#\n" +
                ".....\n" +
                "#.#.#\n" +
                ".....\n" +
                "#.#.#\n";
        testPart1(ex, 5);

        ex = "#####\n" +
                "#####\n" +
                "#####\n" +
                "#####\n" +
                "#####\n";
        testPart1(ex, 30);
    }
}
