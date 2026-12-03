package de.tobiasarens.aoc26.day01;

import de.tobiasarens.aoc26.AocController;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;

@SpringBootTest
public class Day01TestExample {

    @Autowired
    private AocController controller;

    @Test
    public void TestExample() {
        var result = controller.solve(1, 1, TestInput);
        Assertions.assertEquals(186276, result.result());
    }

    @Test
    public void TestPart2() {

        var result = controller.solve(1, 2, TestInput);
        Assertions.assertEquals(193050, result.result());
    }


    private String TestInput = "57\n" +
            "57\n" +
            "55\n" +
            "57\n" +
            "76\n" +
            "78\n" +
            "57\n" +
            "45\n" +
            "43\n" +
            "78\n" +
            "43\n" +
            "76\n" +
            "43\n" +
            "78\n" +
            "57\n" +
            "45\n" +
            "57\n" +
            "76\n" +
            "43\n" +
            "43\n" +
            "76\n";

}
