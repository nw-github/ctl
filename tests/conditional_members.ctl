// Output: Pass!

mod inner {
    pub struct Record {
        $[cfg(test)]
        hidden: Missing = missing(),
        $[cfg("ctl:debug")]
        pub value: int,
    }
}

union Choice {
    $[cfg(test)]
    shared hidden: Missing,
    $[cfg(test)]
    Hidden(Missing),
    Visible(int),
}

unsafe union Storage {
    $[cfg(test)]
    hidden: Missing,
    value: int,
}

fn main() {
    let record = inner::Record(value: 42);
    let choice = Choice::Visible(record.value);
    match choice {
        :Visible(value) => assert_eq(value, 42),
    }
    let _ = Storage(value: 42);
    println("Pass!");
}
