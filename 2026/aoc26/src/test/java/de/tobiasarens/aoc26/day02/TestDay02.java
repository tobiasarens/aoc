package de.tobiasarens.aoc26.day02;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

public class TestDay02 {

    private Day02Service service = new Day02Service();

    private void testPart1(String input, int expectedResult) {
        var result = service.part1(input);
        System.out.println("Steps:");
        result.getSteps().forEach(System.out::println);
        Assertions.assertEquals(expectedResult, result.result());
    }

    private void testPart2(String input, int expectedResult) {
        var result = service.part2(input);
        Assertions.assertEquals(expectedResult, result.result());
    }

    @Test
    public void testSample1Part1() {
        testPart1("obbvb", 16);
    }


    @Test
    public void testSample2Part1() {
        testPart1("roygbv", 11);
    }


    @Test
    public void testSample3Part1() {
        testPart1("vbgyor", 30);
    }

    @Test
    public void testSample4Part1() {
        testPart1("vvvvvv", 35);
    }

    @Test
    public void testPart2() {
        testPart2("rybryb", 32);
        testPart2("rvvvbg", 33);
        testPart2("groovyyoyo", 55);
        testPart2("roygbvroygbvroygbv", 103);
    }

}
