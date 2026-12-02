package de.tobiasarens.aoc26.day02;

import de.tobiasarens.aoc26.common.DayResult;
import lombok.AllArgsConstructor;
import lombok.Data;

import java.util.ArrayList;
import java.util.List;

@Data
@AllArgsConstructor
public class Day02Result implements DayResult {
    private int result;

    private List<Integer> steps;


    public int result() {
        return result;
    }
}
