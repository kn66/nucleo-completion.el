include!("normalize_data.rs");

const DATA1_START: u32 = DATA1[0].0 as u32;
const DATA1_END: u32 = DATA1[DATA1.len() - 1].0 as u32 + 1;
const LEN1: usize = (DATA1_END - DATA1_START) as usize;
static TABLE1: [char; LEN1] = generate_table(&DATA1);

const fn generate_table<const LEN: usize>(sparse_data: &[(char, char)]) -> [char; LEN] {
    let mut table: [char; LEN] = ['\0'; LEN];
    let start = sparse_data[0].0 as u32;
    let mut i = 0u32;
    let mut j = 0;
    while i < table.len() as u32 {
        let key = char::from_u32(start + i).expect("invalid Unicode scalar in normalization table");
        if sparse_data[j].0 == key {
            table[i as usize] = sparse_data[j].1;
            j += 1;
        } else {
            //identity
            table[i as usize] = key;
        }
        i += 1;
    }
    assert!(
        j == sparse_data.len(),
        "normalization keys must be strictly increasing"
    );
    table
}
const DATA2_START: u32 = DATA2[0].0 as u32;
const DATA2_END: u32 = DATA2[DATA2.len() - 1].0 as u32 + 1;
const LEN2: usize = (DATA2_END - DATA2_START) as usize;
static TABLE2: [char; LEN2] = generate_table(&DATA2);

const DATA3_START: u32 = DATA3[0].0 as u32;
const DATA3_END: u32 = DATA3[DATA3.len() - 1].0 as u32 + 1;
const LEN3: usize = (DATA3_END - DATA3_START) as usize;
static TABLE3: [char; LEN3] = generate_table(&DATA3);

const DATA4_START: u32 = DATA4[0].0 as u32;
const DATA4_END: u32 = DATA4[DATA4.len() - 1].0 as u32 + 1;
const LEN4: usize = (DATA4_END - DATA4_START) as usize;
static TABLE4: [char; LEN4] = generate_table(&DATA4);

/// Normalizes a unicode character by converting latin characters
/// which are variants of ASCII characters to their latin equivant.
///
/// # Example
///
/// ``` rust
/// # use nucleo_matcher::chars::normalize;
///
/// assert_eq!(normalize('ä'), 'a');
/// ```
pub fn normalize(c: char) -> char {
    let i = c as u32;
    if i < DATA1_START || i >= DATA4_END {
        return c;
    }
    if i < DATA1_END {
        return TABLE1[(i - DATA1_START) as usize];
    }
    if i < DATA2_START {
        return c;
    }
    if i < DATA2_END {
        return TABLE2[(i - DATA2_START) as usize];
    }
    if i < DATA3_START {
        return c;
    }
    if i < DATA3_END {
        return TABLE3[(i - DATA3_START) as usize];
    }
    if i < DATA4_START {
        return c;
    }
    TABLE4[(i - DATA4_START) as usize]
}
