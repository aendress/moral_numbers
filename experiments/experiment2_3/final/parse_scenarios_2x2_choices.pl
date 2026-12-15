#!/Users/endress/bin/perl

use strict;
use warnings;

use List::Util 'shuffle';

use XML::LibXML;

use Text::CSV_XS qw (csv);


$\ = "\n";

############################
# ~    READ ARGUMENTS    ~ #
############################

my ($scenario_file, $condition_file, $design_matrix_file, $block_prefix, $print_demographics_flag, $qualtrics_file);

if (@ARGV > 4){ 
  $print_demographics_flag = $ARGV[4];
} else {
    $print_demographics_flag = 1;
}

if (@ARGV > 3){
  $block_prefix = $ARGV[3];
} else {
  $block_prefix = 'scenarios';
}


if (@ARGV > 2){
  $design_matrix_file = $ARGV[2];
} else {
  $design_matrix_file = "";
}

if (@ARGV > 1){
  $condition_file = $ARGV[1];
} else {
  $condition_file = 'number_conds_2x2.csv';
}

if (@ARGV > 0){
 $scenario_file = $ARGV[0];
} elsif (@ARGV < 3){
 $scenario_file = "scenarios.xml";
}


if (@ARGV > 5){ 
  $qualtrics_file = $ARGV[5];
} else {
  $qualtrics_file = $scenario_file;
  $qualtrics_file =~ s/\..{3}$/\.qualtrics.txt/;
}



#######################
# ~    READ FILES   ~ #
#######################

# Read in the nummber conditions
# This is a reference to an array of hash references
my $number_conds = csv(
    in      => $condition_file,
    sep     => ',',
    headers => "auto"
);  
#map {print $_->{'n_victims'} } @$number_conds;

# Read in the scenarios
#my $dom = XML::LibXML->load_xml(string => $text);
my $dom = XML::LibXML->load_xml(location => $scenario_file);


my $n_scenarios = scalar @{$dom->findnodes('/experiment/scenario')};

# Generate a randomized latin square
# This is an array of arrays and might be loaded from a file in the future
my @design_matrix = random_ls ($n_scenarios);

open (OUT, ">$qualtrics_file")
  or die "Cannot open file $qualtrics_file: $!";

##############################
# ~    DO VERIFICATIONS    ~ #
##############################

warn "Number of scenarios (", $n_scenarios, ") does not match number of conditions (", scalar @$number_conds, ")."
  unless ($n_scenarios == scalar @$number_conds);

#########################
# ~    PRINT STUFF    ~ #
#########################

print OUT '[[AdvancedFormat]]' . "\n";

# Print demographic questions for qualtrics
if ($print_demographics_flag > 0){
  print_demographics ();
}


# Print blocks
# Each block is a row in the design matrix

# Counterbalance option order across participants
foreach my $switchOptionOrder (0..1) {

  my $option_order_label = ($switchOptionOrder == 0) ?
    'high_ratio_first' :
    'high_ratio_second';

  
  foreach my $block (0..$#design_matrix){
    # Print header for block
    #print OUT "[[Block:Scenarios." . $block . ".order." . $switchOptionOrder . "]]\n";
    print OUT "[[Block:" . "$block_prefix." . $block . ".optionOrder." . $option_order_label . "]]\n";
    
    my $n_scenario = 0;
    foreach my $scenario ($dom->findnodes('/experiment/scenario')) {
      
      print_scenario_2x2 ($scenario,
			  $number_conds->[$design_matrix[$block]->[$n_scenario]],
			  $switchOptionOrder,
			  $option_order_label
			 );
      
      $n_scenario++;
      
    }

    print OUT "[[PageBreak]]\n"
      if ($block < $#design_matrix);
    
  }
}
######################
# ~    CLEAN UP    ~ #
######################

close (OUT);

##############################
# ~    HELPER FUNCTIONS    ~ #
##############################

sub print_scenario
{
  my ($scenario, $replacement_hash) = @_;

  my $label = get_question_id ($scenario->findvalue('./label'),
			      $replacement_hash);
    
  print OUT "[[Question:MC:SingleAnswer:Horizontal]]";
  print OUT "[[ID:" . $label . "]]"; # Create label from label and number condition


  print OUT '<b>' . $scenario->findvalue('./title') . "</b><br><br>\n";
  
  print OUT replace_vars( $scenario->findvalue('./text'), $replacement_hash ) . "<br><br>\n";

  print OUT replace_vars( $scenario->findvalue('./question'), $replacement_hash ) . "<br><br>\n";

  print OUT "[[AdvancedChoices]]";
  foreach my $choice (1..$scenario->findvalue('./nchoices')){
    print OUT "[[Choice:$choice]]";
    if ($choice == 1){
      print OUT "$choice: Completely unacceptable";
    } elsif ($choice == $scenario->findvalue('./nchoices')) {
      print OUT "$choice: Completely acceptable";
    } else {
      print OUT $choice;
    }
  }  
  print OUT "[[PageBreak]]";
}
  
sub print_scenario_2x2
{
  my ($scenario, $replacement_hash, $switchOptionOrder, $option_order_label) = @_;

  my $label = get_question_id ($scenario->findvalue('./label'),
			       $replacement_hash);

  my @optionNodesInOrder = ($switchOptionOrder == 0) ?
    ('./option1', './option2') :
    ('./option2', './option1');
  
  print OUT "[[Question:MC:SingleAnswer:Horizontal]]";
  print OUT "[[ID:" . $label . "." . $option_order_label . "]]"; # Create label from label and number condition


  print OUT '<b>' . $scenario->findvalue('./title') . "</b><br><br>\n";
  
  print OUT replace_vars( $scenario->findvalue('./text'), $replacement_hash ) . "<br><br>\n";

  # Start options
  print OUT "<ul>\n";

  for my $currentOptionNode (0..$#optionNodesInOrder) {
    print OUT "<li>";

    print OUT '<i>Option' . ($currentOptionNode + 1) .  '</i>: ' .
      replace_vars( $scenario->findvalue($optionNodesInOrder[$currentOptionNode]),
		    $replacement_hash );
    
    print OUT "</li>\n";
  }

  print OUT "</ul><br<br><br>\n";
  # End options
  
  print OUT replace_vars( $scenario->findvalue('./question'), $replacement_hash ) . "<br><br>\n";

  print OUT "[[AdvancedChoices]]";
  foreach my $choice (1..$scenario->findvalue('./nchoices')){
    print OUT "[[Choice:$choice]]";
    if ($choice == 1){
      print OUT "$choice: Definitely Option 1";
    } elsif ($choice == $scenario->findvalue('./nchoices')) {
      print OUT "$choice: Definitely Option 2";
    } else {
      print OUT $choice;
    }
  }  
#  print OUT "[[PageBreak]]";
}
  

sub get_question_id
{
  my ($scenario_label, $replacement_hash) = @_;

  my @label = ("scenario", $scenario_label);

  foreach my $k (sort (keys %{$replacement_hash})){
    push (@label, ($k, $replacement_hash->{$k}))
          unless ($k =~ /experiment/i);
  }

  return join(".", @label);
  
}
  
sub replace_vars
{
  my ($text, $replacement_hash) = @_;

  foreach my $k (keys %{$replacement_hash}){

    if (($k !~ /experiment/i) &&
	($text =~ /$k/)) {
      if ($replacement_hash->{$k} == 1){

	$text =~ /$k\s+(\S+)[\s,.]/;

	my $nextWord = $1;
	
	if ($nextWord eq "people"){

	  $text =~ s/$k\s+people/1 person/;

	} elsif ($nextWord =~ /s$/) {

	  my $nextWordSing = $nextWord;
	  $nextWordSing =~ s/s$//;

	  $text =~ s/$k\s$nextWord/1 $nextWordSing/;
	  
	} else {

	  $text =~ s/$k/$replacement_hash->{$k}/g
	  
	}
	
      } else {
	
	$text =~ s/$k/$replacement_hash->{$k}/g
	  
      }
    }
  }

  return ($text);
  
}

# From https://rosettacode.org/wiki/Random_Latin_Squares
sub random_ls {
    my($n) = @_;
    my(@cols,@symbols,@ls_sym);
 
    # build n-sized latin square
    my @ls = [0,];
    for my $i (1..$n-1) {
        @{$ls[$i]} = @{$ls[0]};
        splice(@{$ls[$_]}, $_, 0, $i) for 0..$i;
    }
 
    # shuffle rows and columns
    @cols = shuffle 0..$n-1;
    @ls = map [ @{$_}[@cols] ], @ls[shuffle 0..$n-1];
 
}
 

sub print_demographics
{

  print OUT <<'END_DEMOGRAPHICS';
[[Block:Demographics]]
[[Question:TextEntry]]
[[ID:d1]]
Some demographics


[[PageBreak]]

END_DEMOGRAPHICS
}
