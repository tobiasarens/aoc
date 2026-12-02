package de.tobiasarens.aoc26.day01;

import java.util.Arrays;
import java.util.List;
import java.util.stream.Stream;

public class InputMapper {

    public static List<String> splitOnNewLine(String input) {
        return Arrays.asList(input.split("\\n"));
    }

}
