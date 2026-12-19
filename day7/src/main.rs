use std::{
    collections::HashMap,
    error::Error,
    fmt::Debug,
    io::{Read, stdin},
    ops,
};

#[derive(Clone, Copy)]
struct Loc {
    x: isize,
    y: isize,
}

impl Debug for Loc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.x);
        write!(f, ",");
        write!(f, "{}", self.y);
        Ok(())
    }
}

impl ops::Add for Loc {
    type Output = Loc;

    fn add(self, rhs: Self) -> Self::Output {
        Self {
            x: self.x + rhs.x,
            y: self.y + rhs.y,
        }
    }
}

impl ops::Sub for Loc {
    type Output = Loc;

    fn sub(self, rhs: Self) -> Self::Output {
        Self {
            x: self.x - rhs.x,
            y: self.y - rhs.y,
        }
    }
}

impl Loc {
    fn parse(input: &str) -> Result<Self, String> {
        let (x, y) = input.split_once(",").ok_or("No delim")?;
        Ok(Self {
            x: x.parse().map_err(|_| "Invalid int")?,
            y: y.parse().map_err(|_| "Invalid int")?,
        })
    }

    fn between(a: Self, b: Self) -> Self {
        Self {
            x: (a.x + b.x) / 2,
            y: (a.y + b.y) / 2,
        }
    }

    fn invert(&self) -> Self {
        Self {
            x: -self.x,
            y: -self.y,
        }
    }
}

#[derive(Debug, Clone)]
enum LocInstr {
    At(Loc),
    From {
        delta: Loc,
        from: String,
    },
    Between {
        a: String,
        b: String,
    },
    /// Forms an evenly distributed set of three points with two other locations
    /// i.e its on either side
    EvenTrio {
        middle: String,
        other: String,
    },
}

impl LocInstr {
    /// Parse an "is ..." prefixed instr stringj
    fn parse(input: &str) -> Result<Self, String> {
        if let Some(s) = input.strip_prefix("is at ") {
            return Ok(Self::At(Loc::parse(s)?));
        }

        if let Some(s) = input.strip_prefix("is between ") {
            let (a, b) = s.split_once(" and ").ok_or("Missing and delim")?;
            let (a, b) = (a.into(), b.into());
            return Ok(Self::Between { a, b });
        }

        if let Some(s) = input.strip_prefix("is ") {
            let (delta, from) = s.split_once(" from ").ok_or("No from delim")?;
            let delta = Loc::parse(delta)?;
            return Ok(Self::From {
                delta,
                from: from.into(),
            });
        }

        Err(format!("Invalid location instruction {input:?}"))?
    }
}

#[derive(Debug, Clone)]
struct InstrSet(pub HashMap<String, LocInstr>);

impl InstrSet {
    fn parse(input: &str) -> Result<Self, String> {
        let entries = input
            .trim()
            .lines()
            .map(|l| {
                let (name, rest) = l.split_once(" ").ok_or("Missing whitespace delim")?;
                Ok((name.to_owned(), LocInstr::parse(rest)?))
            })
            .collect::<Result<HashMap<String, LocInstr>, String>>()?;
        Ok(Self(entries))
    }

    fn loc_of(&self, node: &str) -> Option<Loc> {
        match self.0.get(node)? {
            LocInstr::At(loc) => Some(*loc),
            _ => None,
        }
    }

    /// If there are locations only mentioned in expressions
    /// but not as productions
    /// then add them in
    /// SORT OF like a symmetric closure
    fn symm_closure(&mut self) {
        let keys = { self.0.keys().cloned().collect::<Vec<_>>() };
        for key in keys.into_iter() {
            let recipe = self.0.get(&key).unwrap().clone();
            match recipe {
                LocInstr::At(_) => {}
                LocInstr::EvenTrio { .. } => {}
                LocInstr::From { delta, from } => {
                    // Insert it a new recipe if we dont have it
                    self.0.entry(from).or_insert_with(|| LocInstr::From {
                        from: key,
                        delta: delta.invert(),
                    });
                }
                LocInstr::Between { a, b } => {
                    // so `key` is between `a` and `b`
                    // thus we can add two now recipes
                    // for a and b for when we know `key`

                    self.0
                        .entry(a.clone())
                        .or_insert_with(|| LocInstr::EvenTrio {
                            middle: key.clone(),
                            other: b.clone(),
                        });
                    self.0
                        .entry(b.clone())
                        .or_insert_with(|| LocInstr::EvenTrio {
                            middle: key,
                            other: a,
                        });
                }
            }
        }
    }

    /// What im thinking is, first we invert the relation to find a dependency tree
    /// so e.g for the sample line "B is X, Y from A", we store the A->B relation
    /// then, we can explore the graph and find known locations using something like a tree span
    /// algo. At the end we should know all the locations if there is enough information
    fn solve(&mut self) {
        // Create a tree-like structure
        // A -> B if B depends on A e.g "B is X,Y from A"
        let mut children_of: HashMap<String, Vec<String>> = HashMap::new();
        let mut frontier: Vec<String> = Vec::new();
        for (key, instr) in self.0.iter() {
            match instr {
                LocInstr::From { from, .. } => {
                    children_of
                        .entry(from.clone())
                        .or_default()
                        .push(key.into());
                }
                LocInstr::Between { a, b } => {
                    children_of.entry(a.clone()).or_default().push(key.into());
                    children_of.entry(b.clone()).or_default().push(key.into());
                }
                LocInstr::EvenTrio { middle, other } => {
                    children_of
                        .entry(middle.clone())
                        .or_default()
                        .push(key.into());
                    children_of
                        .entry(other.clone())
                        .or_default()
                        .push(key.into());
                }
                _ => {
                    frontier.push(key.into());
                }
            }
        }

        // While there are entries in the frontier
        // check if them alone give us any new locations
        while let Some(next) = frontier.pop() {
            let Some(children) = children_of.get(&next) else {
                continue;
            };

            // If the node is in frontier, it is a known coord
            // so we can resolve to that here
            let next_loc = self.loc_of(&next).unwrap();

            // Does `known` give us any of these children?
            for possible in children {
                let possible_instr = self.0.get(possible).unwrap();
                match possible_instr {
                    LocInstr::At(..) => { /* Do nothing */ }
                    LocInstr::From { delta, from } => {
                        // In this scenario, the `from` should be `next`
                        debug_assert_eq!(from, &next);

                        // But this means we now know this location
                        let loc = next_loc + *delta;
                        self.0.insert(possible.into(), LocInstr::At(loc));
                        frontier.push(possible.into());
                    }
                    LocInstr::Between { a, b } => {
                        // In this scenario, either could be the `next`
                        debug_assert!(a == &next || b == &next);

                        // But we *may* know the location now
                        if a == &next && self.loc_of(b).is_some() {
                            self.0.insert(
                                possible.into(),
                                LocInstr::At(Loc::between(next_loc, self.loc_of(b).unwrap())),
                            );
                            frontier.push(possible.into());
                        } else if b == &next && self.loc_of(a).is_some() {
                            self.0.insert(
                                possible.into(),
                                LocInstr::At(Loc::between(next_loc, self.loc_of(a).unwrap())),
                            );
                            frontier.push(possible.into());
                        }
                    }
                    LocInstr::EvenTrio { middle, other } => {
                        if let (Some(middle), Some(other)) =
                            (self.loc_of(middle), self.loc_of(other))
                        {
                            let mto = other - middle;
                            let x = middle - mto;
                            self.0.insert(possible.into(), LocInstr::At(x));
                            frontier.push(possible.into());
                        }
                    }
                }
            }
        }
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut s = String::new();
    stdin().read_to_string(&mut s)?;

    // Solve the input
    let mut input = InstrSet::parse(&s)?;
    input.solve();

    // Report shovel position
    eprintln!(
        "P1={:?}",
        input.loc_of("SHOVEL").expect("Could not find shovel")
    );

    // TODO: okay its not working because turns out there are multiples w/ the same key
    //       so even at parsing time I was throwing stuff away
    //       need to redo the parsing to return a list of (String, Instr) pairs
    //       or actually maybe its HashMap<String, Vec<Instr> OR Loc> where AT instructions
    //       aren't doubled up?? and then while constructing the set we create backwards pointing ones hmmm

    // Or maybe we just have a list of productions and then an index from locations to productions which mention them
    // for quick lookup in both direction
    // and likely a seperate lookup table for known locations perhaps

    // Then add in more points and re-solve
    input.symm_closure();
    input.solve();

    let mut related = Vec::<String>::new();
    let mut frontier = vec![input.0.get("X").unwrap()];
    while let Some(next) = frontier.pop() {
        // TODO
    }

    eprintln!("P2={:?}", input.loc_of("X").expect("Could not find X"));

    Ok(())
}
