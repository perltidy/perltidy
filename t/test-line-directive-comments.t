# Test that an indented comment which perl would read as a line directive
# in the first column, like '    # line 100 here', is not moved there: it
# would then change the line numbers and file name seen by perl.  A second
# run must not change the output either.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $top_level = <<'EOS';
if (1) { warn "b" }
    # line 100 here
warn "c";
EOS

my $in_block = <<'EOS';
sub f {
    # line 7 "x.pl"
    return 1;
}
EOS

my @cases = (
    {
        name   => 'top level',
        params => [],
        source => $top_level,
        expect => $top_level,
    },
    {
        name   => 'block with -nibc',
        params => ['-nibc'],
        source => $in_block,
        expect => $in_block,
    },
    {
        name   => 'block with -i=0',
        params => ['-i=0'],
        source => $in_block,
        expect => <<'EOS',
sub f {
    # line 7 "x.pl"
return 1;
}
EOS
    },
    {
        name   => 'deleted with -dbc',
        params => ['-dbc'],
        source => $top_level,
        expect => <<'EOS',
if (1) { warn "b" }
warn "c";
EOS
    },
);

plan tests => 2 * @cases;

sub tidy {
    my ( $source, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $case->{source}, @params );
    my $second = tidy( $first,          @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $first,          "$case->{name}: second run" );
}
