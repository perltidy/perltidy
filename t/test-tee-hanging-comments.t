# Test that the hanging side comments are written to the .TEE file with
# the side comments, by --tee-side-comments (-tsc), as the manual says,
# and not with the block comments, by --tee-block-comments (-tbc).  The
# .TEE lines were chosen as the lines were read, before the hanging side
# comments were found.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 5;

my $source = <<'EOS';
# a block comment
my $x = 1;    # a side comment
              # a hanging side comment
my $y = 2;
EOS

# Return the .TEE output for some parameters
sub get_tee {
    my ($params) = @_;
    my $output;
    my $teefile;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        source      => \$source,
        destination => \$output,
        perltidyrc  => \$params,
        argv        => q{},
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
        teefile     => \$teefile,
    );
    return defined($teefile) ? $teefile : q{};
}

my $side_comments = <<'EOS';
my $x = 1;    # a side comment
              # a hanging side comment
EOS

is( get_tee('-tsc'), $side_comments, '-tsc: hanging side comment' );
is( get_tee('-tsc -dsc'), $side_comments,
    '-tsc -dsc: written before the deletion' );
is( get_tee('-tbc'), "# a block comment\n", '-tbc: no hanging side comment' );
is( get_tee('-tac'), "# a block comment\n" . $side_comments, '-tac' );

# Without hanging side comments, the comment is a block comment
my $expect = <<'EOS';
# a block comment
              # a hanging side comment
EOS
is( get_tee('-tbc -nhsc'), $expect, '-tbc -nhsc: a block comment' );
