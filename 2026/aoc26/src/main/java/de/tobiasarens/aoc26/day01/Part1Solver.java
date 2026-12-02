package de.tobiasarens.aoc26.day01;

import java.util.Comparator;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

public class Part1Solver implements Solver{
    @Override
    public Day01Output solve(Day01Input input) {

        Map<Integer, Long> result = input.numbers().stream().collect(Collectors.groupingBy(integer -> integer, Collectors.counting()));

        var sorted = result.entrySet().stream().sorted(Map.Entry.comparingByValue()).toList().reversed();

        return  new Day01Output((int) (sorted.get(0).getKey() * sorted.get(1).getKey() * sorted.get(2).getKey()));
    }
}
