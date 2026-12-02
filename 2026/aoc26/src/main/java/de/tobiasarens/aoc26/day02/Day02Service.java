package de.tobiasarens.aoc26.day02;

import de.tobiasarens.aoc26.common.DayService;
import de.tobiasarens.aoc26.common.DaySolver;

import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Gatherers;


@DaySolver(2)
public class Day02Service extends DayService {



    @Override
    public Day02Result part1(String input) {

        input = 'r' + input;

        List<Integer> steps = input.chars().mapToObj(c -> (char) c)
                .gather(Gatherers.windowSliding(2))
                .filter(window -> window.size() == 2)
                .map(window -> diff(window.get(0), window.get(1))).toList();

        int sum = steps.stream().reduce(0, Integer::sum);

        return new Day02Result(sum, steps);
    }

    @Override
    public Day02Result part2(String input) {

         Map<Character, Long> counts = input.chars().mapToObj(c -> (char) c ).collect(Collectors.groupingBy(i -> i, Collectors.counting()));

         List<Map.Entry<Character, Long>> sortedEntries = counts.entrySet().stream()
                 .sorted((o1, o2) -> Integer.compare(-mapToInt(o1.getKey()), -mapToInt(o2.getKey())))
                 .toList();

         char last = ' ';
         int result = 0;

         for (var entry : sortedEntries) {
             result += (entry.getValue() - 1) * 6;
             if (last != ' ') {
                 result += diff(last, entry.getKey());
             } else {
                 result += 6;
             }
             last = entry.getKey();
         }

        return new Day02Result(result, Collections.emptyList());
    }

    private int mapToInt(char c) {
        return switch (c) {
            case 'r' -> 6;
            case 'o' -> 1;
            case 'y' -> 2;
            case 'g' -> 3;
            case 'b' -> 4;
            case 'v' -> 5;

            default -> throw new IllegalStateException("Unexpected value: " + c);
        };
    }

    private int diff(char current, char next) {
        int inext = mapToInt(next);
        int icurrent = mapToInt(current);

        int diff = inext - icurrent;
        while (diff <= 0) {
            diff += 6;
        }
        return diff;
    }
}
