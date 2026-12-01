package Elara;

public class Prelude {
    public static final Func<Long, Func<Long, Long>> add = (a) -> (b) -> a + b;
    public static final Func<Long, Func<Long, Long>> minus = (a) -> (b) -> a - b;
    public static final Func<Long, Func<Long, Long>> times = (a) -> (b) -> a * b;
    public static final Func<Long, Func<Long, Long>> divide = (a) -> (b) -> a / b;
    public static final Func<Long, Func<Long, Long>> remainder = (a) -> (b) -> a % b;


    public static final Func<Long, Long> negate = (a) -> -a;
}
