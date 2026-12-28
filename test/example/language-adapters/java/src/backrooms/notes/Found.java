package backrooms.notes;

import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/** Which level a note was found on, and by whom. */
@Retention(RetentionPolicy.RUNTIME)
@Target(ElementType.FIELD)
@interface Found {
    int level();

    String[] by() default {"a wanderer"};
}
