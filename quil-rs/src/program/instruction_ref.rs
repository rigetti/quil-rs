use crate::{
    instruction::{
        write_declaration, write_frame_definition, write_waveform_definition,
        CalibrationDefinition, CircuitDefinition, Declaration, FrameAttributes, FrameDefinition,
        FrameIdentifier, GateDefinition, Instruction, MeasureCalibrationDefinition, Pragma,
        Waveform, WaveformDefinition,
    },
    program::MemoryRegion,
    quil::{Quil, ToQuilError},
};

/// A borrowed view of one of the instructions that make up a [`Program`](super::Program),
/// as produced by [`Program::iter_instructions`](super::Program::iter_instructions).
///
/// A [`Program`](super::Program) does not store most of its definitions as [`Instruction`]s:
/// for instance, declarations are stored as a name and a [`MemoryRegion`].
/// So, unlike the body of the program, they cannot be lent out as `&Instruction`.
/// This type lets them be inspected and written as Quil without cloning them;
/// use [`InstructionRef::to_instruction`] when an owned [`Instruction`] is needed.
#[derive(Clone, Copy, Debug)]
pub enum InstructionRef<'a> {
    /// A `PRAGMA EXTERN` instruction.
    ExternPragma(&'a Pragma),
    /// A `DECLARE` instruction.
    Declaration {
        name: &'a str,
        region: &'a MemoryRegion,
    },
    /// A `DEFFRAME` instruction.
    FrameDefinition {
        identifier: &'a FrameIdentifier,
        attributes: &'a FrameAttributes,
    },
    /// A `DEFWAVEFORM` instruction.
    WaveformDefinition {
        name: &'a str,
        definition: &'a Waveform,
    },
    /// A `DEFCAL` instruction.
    CalibrationDefinition(&'a CalibrationDefinition),
    /// A `DEFCAL MEASURE` instruction.
    MeasureCalibrationDefinition(&'a MeasureCalibrationDefinition),
    /// A `DEFGATE` instruction.
    GateDefinition(&'a GateDefinition),
    /// A `DEFCIRCUIT` instruction.
    CircuitDefinition(&'a CircuitDefinition),
    /// An instruction from the body of the program.
    Body(&'a Instruction),
}

impl<'a> InstructionRef<'a> {
    /// Clone the referenced data into an owned [`Instruction`].
    pub fn to_instruction(self) -> Instruction {
        match self {
            Self::ExternPragma(pragma) => Instruction::Pragma(pragma.clone()),
            Self::Declaration { name, region } => Instruction::Declaration(Declaration {
                name: name.to_string(),
                size: region.size.clone(),
                sharing: region.sharing.clone(),
            }),
            Self::FrameDefinition {
                identifier,
                attributes,
            } => Instruction::FrameDefinition(FrameDefinition {
                identifier: identifier.clone(),
                attributes: attributes.clone(),
            }),
            Self::WaveformDefinition { name, definition } => {
                Instruction::WaveformDefinition(WaveformDefinition {
                    name: name.to_string(),
                    definition: definition.clone(),
                })
            }
            Self::CalibrationDefinition(calibration) => {
                Instruction::CalibrationDefinition(calibration.clone())
            }
            Self::MeasureCalibrationDefinition(calibration) => {
                Instruction::MeasureCalibrationDefinition(calibration.clone())
            }
            Self::GateDefinition(definition) => Instruction::GateDefinition(definition.clone()),
            Self::CircuitDefinition(definition) => {
                Instruction::CircuitDefinition(definition.clone())
            }
            Self::Body(instruction) => instruction.clone(),
        }
    }
}

impl Quil for InstructionRef<'_> {
    fn write(
        &self,
        writer: &mut impl std::fmt::Write,
        fall_back_to_debug: bool,
    ) -> Result<(), ToQuilError> {
        match *self {
            Self::ExternPragma(pragma) => pragma.write(writer, fall_back_to_debug),
            Self::Declaration { name, region } => write_declaration(
                writer,
                name,
                &region.size,
                region.sharing.as_ref(),
                fall_back_to_debug,
            ),
            Self::FrameDefinition {
                identifier,
                attributes,
            } => write_frame_definition(writer, identifier, attributes, fall_back_to_debug),
            Self::WaveformDefinition { name, definition } => {
                write_waveform_definition(writer, name, definition, fall_back_to_debug)
            }
            Self::CalibrationDefinition(calibration) => {
                calibration.write(writer, fall_back_to_debug)
            }
            Self::MeasureCalibrationDefinition(calibration) => {
                calibration.write(writer, fall_back_to_debug)
            }
            Self::GateDefinition(definition) => definition.write(writer, fall_back_to_debug),
            Self::CircuitDefinition(definition) => definition.write(writer, fall_back_to_debug),
            Self::Body(instruction) => instruction.write(writer, fall_back_to_debug),
        }
    }
}
